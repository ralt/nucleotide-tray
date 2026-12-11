(in-package #:nucleotide-tray)

(defconstant +system-bus+ 1)
(defparameter +default-audio-sink+ "@DEFAULT_AUDIO_SINK@")

(foreign-pointer-routine g-dbus-address-get-for-bus-sync system-area-pointer (kind int) cancellable error)
(foreign-pointer-routine g-dbus-connection-new-for-address-sync system-area-pointer
  address (flags unsigned-int) observer cancellable error)
(foreign-pointer-routine g-dbus-connection-is-closed int connection)
(foreign-pointer-routine g-free void memory)
(foreign-pointer-routine g-dbus-connection-call-sync system-area-pointer
  connection (destination c-string) (path c-string) (interface c-string)
  (method c-string) parameters reply-type (flags unsigned-int) (timeout int)
  cancellable error)
(foreign-pointer-routine g-variant-get-double double value)
(foreign-pointer-routine g-variant-get-uint32 unsigned-int value)
(foreign-pointer-routine g-variant-get-int64 (signed 64) value)

(defstruct tray-volume percent muted-p)
(defstruct tray-battery percent icon state time-to-empty time-to-full)
(defstruct tray-indicators
  (lock (sb-thread:make-mutex))
  (wake (sb-thread:make-semaphore))
  worker stopping-p actions volume battery)

(defun run-tray-wpctl (&rest arguments)
  (handler-case
      (let ((process (sb-ext:run-program "wpctl" arguments :search t :wait nil
                                        :input nil :output :stream :error nil)))
        (unwind-protect
             (sb-ext:with-timeout 2
               (let ((line (read-line (sb-ext:process-output process) nil)))
                 (sb-ext:process-wait process)
                 (when (eql (sb-ext:process-exit-code process) 0) line)))
          (when (sb-ext:process-alive-p process)
            (sb-ext:process-kill process 9)
            (sb-ext:process-wait process))
          (sb-ext:process-close process)))
    (error () nil)))

(defun parse-tray-volume (line)
  (when (and line (uiop:string-prefix-p "Volume: " line))
    (let* ((end (or (position #\Space line :start 8) (length line)))
           (dot (position #\. line :start 8 :end end))
           (whole (ignore-errors (parse-integer line :start 8 :end (or dot end))))
           (fraction (if dot
                         (let ((digits (ignore-errors (parse-integer line :start (1+ dot) :end end))))
                           (when digits (/ digits (expt 10 (- end dot 1)))))
                         0)))
      (when (and whole fraction (<= 0 whole) (<= 0 fraction))
        (make-tray-volume :percent (round (* 100 (+ whole fraction)))
                          :muted-p (not (null (search "[MUTED]" line :start2 end))))))))

(defun set-tray-volume (action)
  (case action
    (:mute (run-tray-wpctl "set-mute" +default-audio-sink+ "toggle"))
    ((:louder :quieter)
     (run-tray-wpctl "set-volume" "-l" "1.0" +default-audio-sink+
                     (if (eq action :louder) "5%+" "5%-")))))

(defun tray-battery-property (properties name signature reader)
  (with-variant (value (g-variant-lookup-value properties name (null-pointer)))
    (when (variant-type-p value signature) (funcall reader value))))

(defun connect-tray-system-bus ()
  (let ((address (g-dbus-address-get-for-bus-sync +system-bus+ (null-pointer) (null-pointer))))
    (if (pointer-null-p address)
        address
        (unwind-protect
             ;; Authenticate as a client and register with the message bus.
             (g-dbus-connection-new-for-address-sync address 9 (null-pointer)
                                                     (null-pointer) (null-pointer))
          (g-free address)))))

(defun read-tray-battery (bus)
  (with-variant (reply (g-dbus-connection-call-sync
                        bus "org.freedesktop.UPower" "/org/freedesktop/UPower/devices/DisplayDevice"
                        *dbus-properties* "GetAll"
                        (variant-tuple (g-variant-new-string "org.freedesktop.UPower.Device"))
                        (null-pointer) 0 +dbus-timeout-ms+ (null-pointer) (null-pointer)))
    (when (variant-type-p reply "(a{sv})")
      (with-variant (properties (g-variant-get-child-value reply 0))
        (when (property-boolean properties "IsPresent" nil)
          (let ((percent (tray-battery-property properties "Percentage" "d" #'g-variant-get-double)))
            (when (and percent (<= 0 percent 100))
              (make-tray-battery
               :percent (round percent)
               :icon (property-string properties "IconName")
               :state (tray-battery-property properties "State" "u" #'g-variant-get-uint32)
               :time-to-empty (tray-battery-property properties "TimeToEmpty" "x" #'g-variant-get-int64)
               :time-to-full (tray-battery-property properties "TimeToFull" "x" #'g-variant-get-int64)))))))))

(defun run-tray-indicators (indicators changed)
  (let ((bus (null-pointer))
        (battery nil)
        (next-battery-read 0))
    (unwind-protect
         (loop
           (multiple-value-bind (actions stopping-p)
               (sb-thread:with-mutex ((tray-indicators-lock indicators))
                 (values (shiftf (tray-indicators-actions indicators) nil)
                         (tray-indicators-stopping-p indicators)))
             (when stopping-p (return))
             (dolist (action (nreverse actions)) (set-tray-volume action)))
           (let ((volume (parse-tray-volume (run-tray-wpctl "get-volume" +default-audio-sink+)))
                 (now (get-internal-real-time)))
             (when (>= now next-battery-read)
               (setf next-battery-read (+ now (* 5 internal-time-units-per-second)))
               (when (and (not (pointer-null-p bus)) (plusp (g-dbus-connection-is-closed bus)))
                 (g-object-unref bus)
                 (setf bus (null-pointer)))
               (when (pointer-null-p bus)
                 (setf bus (connect-tray-system-bus)))
               (setf battery (unless (pointer-null-p bus) (read-tray-battery bus))))
             (when (sb-thread:with-mutex ((tray-indicators-lock indicators))
                     (unless (and (equalp volume (tray-indicators-volume indicators))
                                  (equalp battery (tray-indicators-battery indicators)))
                       (setf (tray-indicators-volume indicators) volume
                             (tray-indicators-battery indicators) battery)
                       t))
               (funcall changed)))
           (sb-thread:wait-on-semaphore (tray-indicators-wake indicators) :timeout 2))
      (unless (pointer-null-p bus) (g-object-unref bus)))))

(defun start-tray-indicators (indicators changed)
  (setf (tray-indicators-worker indicators)
        (sb-thread:make-thread
         (lambda ()
           (handler-case (run-tray-indicators indicators changed)
             (error (condition) (report-tray-error condition))))
         :name "nucleotide-tray indicators")))

(defun stop-tray-indicators (indicators)
  (when (tray-indicators-worker indicators)
    (sb-thread:with-mutex ((tray-indicators-lock indicators))
      (setf (tray-indicators-stopping-p indicators) t))
    (sb-thread:signal-semaphore (tray-indicators-wake indicators))
    (sb-thread:join-thread (tray-indicators-worker indicators) :default nil)))

(defun request-tray-volume (indicators action)
  (sb-thread:with-mutex ((tray-indicators-lock indicators))
    (unless (tray-indicators-actions indicators)
      (sb-thread:signal-semaphore (tray-indicators-wake indicators)))
    (push action (tray-indicators-actions indicators))))
