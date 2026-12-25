(in-package #:nucleotide-tray)

(foreign-pointer-routine g-main-context-new system-area-pointer)
(foreign-pointer-routine g-main-context-push-thread-default void context)
(foreign-pointer-routine g-main-context-pop-thread-default void context)
(foreign-pointer-routine g-main-context-unref void context)
(foreign-pointer-routine g-main-loop-new system-area-pointer context (running int))
(foreign-pointer-routine g-main-loop-run void loop)
(foreign-pointer-routine g-main-loop-quit void loop)
(foreign-pointer-routine g-main-loop-unref void loop)
(foreign-pointer-routine g-main-context-invoke-full void context (priority int) callback data destroy)
(foreign-pointer-routine g-unix-fd-source-new system-area-pointer (fd int) (events unsigned-int))
(foreign-pointer-routine g-idle-source-new system-area-pointer)
(foreign-pointer-routine g-timeout-source-new-seconds system-area-pointer (seconds unsigned-int))
(foreign-pointer-routine g-source-set-callback void source callback data destroy)
(foreign-pointer-routine g-source-attach unsigned-int source context)
(foreign-pointer-routine g-source-unref void source)
(foreign-pointer-routine memfd-create int (name c-string) (flags unsigned-int))

(declaim (ftype function render-native-dashboard native-click native-scroll native-pointer-motion clear-native-icon-cache))

;; Compositors can advertise new DRM formats that predate neither this client
;; nor its protocol XML. This renderer only uses the required XRGB8888 format.
(defmethod wl:wl-enum-keyword :around ((enum (eql 'wl:wl-shm.format)) value)
  (handler-case (call-next-method)
    (simple-error () value)))

(defun native-source (source function)
  (unwind-protect
       (progn
         (g-source-set-callback source (callback function) (null-pointer) (null-pointer))
         (g-source-attach source (native-tray-context *native-tray*)))
    (g-source-unref source)))

(defun native-display-fd (display)
  ;; Wayflan exposes event dispatch. Its socket descriptor is needed only to
  ;; watch the connection alongside D-Bus and timers in the GLib event loop.
  (slot-value (wl::%wl-display-socket display) 'xyz.shunter.wayflan.wire::%fd))

(defun destroy-native-buffers (tray)
  (dolist (buffer (native-tray-buffers tray))
    ;; A release may already be queued. Wayflan cannot dispatch it to a
    ;; destroyed proxy. Retire busy proxies in their release hook instead.
    (unwind-protect
         (unless (native-buffer-busy-p buffer)
           (wl:wl-buffer.destroy (native-buffer-proxy buffer)))
      (sb-posix:munmap (native-buffer-data buffer) (native-buffer-bytes buffer))))
  (setf (native-tray-buffers tray) nil))

(defun new-native-buffer (tray)
  (let* ((width (* (native-tray-width tray) (native-tray-scale tray)))
         (height (* (native-tray-height tray) (native-tray-scale tray)))
         (stride (* width 4))
         (bytes (* stride height))
         (fd (memfd-create "nucleotide-tray" 1)))
    (when (minusp fd) (error "Cannot allocate a Wayland shared-memory buffer"))
    (unwind-protect
         (progn
           (sb-posix:ftruncate fd bytes)
           (let* ((memory (sb-posix:mmap (null-pointer) bytes
                                         (logior sb-posix:prot-read sb-posix:prot-write)
                                         sb-posix:map-shared fd 0))
                  (proxy (handler-case
                             (wl:with-proxy (pool (wl:wl-shm.create-pool
                                                   (native-tray-shm tray) fd bytes))
                               (wl:wl-shm-pool.create-buffer pool 0 width height stride :xrgb8888))
                           (error (condition)
                             (sb-posix:munmap memory bytes)
                             (error condition))))
                  (buffer (make-native-buffer :proxy proxy :data memory :bytes bytes
                                              :width width :height height)))
             (push (wl:evelambda
                     (:release ()
                       (if (member buffer (native-tray-buffers tray))
                           (progn
                             (setf (native-buffer-busy-p buffer) nil)
                             (when (native-tray-dirty-p tray) (queue-native-paint tray)))
                           (wl:wl-buffer.destroy proxy))))
                   (wl:wl-proxy-hooks proxy))
             (push buffer (native-tray-buffers tray))
             buffer))
      (sb-posix:close fd))))

(defun attach-native-frame (tray buffer)
  (let* ((surface (native-tray-surface tray))
         (frame (wl:wl-surface.frame surface)))
    (setf (native-buffer-busy-p buffer) t
          (native-tray-dirty-p tray) nil
          (native-tray-frame tray) frame)
    (push (wl:evelambda
            (:done (time)
             (declare (ignore time))
             (setf (native-tray-frame tray) nil)
             (when (native-tray-dirty-p tray)
               (queue-native-paint tray))))
          (wl:wl-proxy-hooks frame))
    (wl:wl-surface.attach surface (native-buffer-proxy buffer) 0 0)
    (wl:wl-surface.damage-buffer surface 0 0 (native-buffer-width buffer) (native-buffer-height buffer))
    (wl:wl-surface.commit surface)))

(defun paint-native-tray (tray)
  (when (and (native-tray-dirty-p tray) (native-tray-width tray)
             (not (native-tray-frame tray)) (native-tray-surface tray))
    (let ((buffer (or (find-if-not #'native-buffer-busy-p (native-tray-buffers tray))
                      (when (< (length (native-tray-buffers tray)) 2)
                        (new-native-buffer tray)))))
      (when buffer
        (let ((width (native-buffer-width buffer)) (height (native-buffer-height buffer)))
          (draw:with-surface-and-context
              (surface (draw:create-image-surface-for-data (native-buffer-data buffer)
                                                           :rgb24 width height (* width 4)))
            (draw:scale (native-tray-scale tray) (native-tray-scale tray))
            (render-native-dashboard tray))
          (attach-native-frame tray buffer))))))

(define-alien-callable native-paint int ((data system-area-pointer))
  (let ((unused data)) (declare (ignore unused)))
  (when *native-tray*
    (setf (native-tray-paint-source *native-tray*) nil)
    (handler-case (paint-native-tray *native-tray*)
      (error (condition) (report-tray-error condition))))
  0)

(defun queue-native-paint (tray)
  (setf (native-tray-dirty-p tray) t)
  (unless (or (native-tray-paint-source tray) (native-tray-frame tray))
    (setf (native-tray-paint-source tray)
          (native-source (g-idle-source-new) 'native-paint))))

(defun clear-native-surface (tray)
  (when (native-tray-layer tray)
    (when (native-tray-frame tray)
      (wl:destroy-proxy (native-tray-frame tray)))
    (layer::zwlr-layer-surface-v1.destroy (native-tray-layer tray))
    (wl:wl-surface.destroy (native-tray-surface tray))
    (destroy-native-buffers tray)
    (setf (native-tray-layer tray) nil
          (native-tray-output tray) nil
          (native-tray-frame tray) nil
          (native-tray-surface tray) nil
          (native-tray-width tray) nil
          (native-tray-height tray) nil)))

(defun clear-native-hover (tray)
  (setf (native-tray-x tray) nil
        (native-tray-y tray) nil)
  (when (native-tray-hover tray)
    (setf (native-tray-hover tray) nil)
    (queue-native-paint tray)))

(defun native-output-matches-p (output)
  (or (null *background-output*)
      (equal *background-output* (native-output-name output))
      (equal *background-output* (native-output-model output))))

(defun reconcile-native-output (tray)
  (let ((output
          (loop for output being the hash-keys of (native-tray-outputs tray) using (hash-value info)
                when (native-output-matches-p info) return output)))
    (when (and (native-tray-output tray) (not (eq output (native-tray-output tray))))
      (clear-native-hover tray)
      (clear-native-surface tray))
    (when (and output (native-tray-surface tray))
      (let ((scale (max 1 (or (native-output-scale (gethash output (native-tray-outputs tray))) 1))))
        (unless (= scale (native-tray-scale tray))
          (setf (native-tray-scale tray) scale)
          (wl:wl-surface.set-buffer-scale (native-tray-surface tray) scale)
          (destroy-native-buffers tray)
          (queue-native-paint tray))))
    (when (and output (native-tray-shell tray) (native-tray-compositor tray)
               (native-tray-shm tray) (not (native-tray-layer tray)))
      (let* ((info (gethash output (native-tray-outputs tray)))
             (surface (wl:wl-compositor.create-surface (native-tray-compositor tray)))
             (layer (layer::zwlr-layer-shell-v1.get-layer-surface
                     (native-tray-shell tray) surface output :background "nucleotide-tray")))
        (setf (native-tray-output tray) output
              (native-tray-surface tray) surface (native-tray-layer tray) layer
              (native-tray-scale tray) (max 1 (or (native-output-scale info) 1)))
        (wl:wl-surface.set-buffer-scale surface (native-tray-scale tray))
        (layer::zwlr-layer-surface-v1.set-size layer 0 0)
        (layer::zwlr-layer-surface-v1.set-anchor layer '(:top :bottom :left :right))
        (layer::zwlr-layer-surface-v1.set-exclusive-zone layer -1)
        (layer::zwlr-layer-surface-v1.set-keyboard-interactivity layer :none)
        (push (wl:evelambda
                (:configure (serial width height)
                 (layer::zwlr-layer-surface-v1.ack-configure layer serial)
                 (when (and (plusp width) (plusp height))
                   (unless (and (eql width (native-tray-width tray))
                                (eql height (native-tray-height tray)))
                     (destroy-native-buffers tray)
                     (setf (native-tray-width tray) width (native-tray-height tray) height))
                   (queue-native-paint tray)))
                (:closed () (clear-native-surface tray)))
              (wl:wl-proxy-hooks layer))
        (wl:wl-surface.commit surface)))))

(defun bind-native-output (tray registry id version)
  (let* ((output (wl:wl-registry.bind registry id 'wl:wl-output (min version 4)))
         (info (make-native-output :scale 1)))
    (setf (gethash output (native-tray-outputs tray)) info)
    (push (wl:evlambda
            (:geometry (x y width height subpixel make model transform)
             (declare (ignore x y width height subpixel make transform))
             (setf (native-output-model info) model))
            (:name (name) (setf (native-output-name info) name))
            (:scale (scale) (setf (native-output-scale info) scale))
            (:done () (reconcile-native-output tray)))
          (wl:wl-proxy-hooks output))
    output))

(defun bind-native-pointer (tray seat)
  (let ((pointer (wl:wl-seat.get-pointer seat))
        (cursor-device nil))
    (setf (native-tray-pointer tray) pointer)
    (push (wl:evlambda
            (:enter (serial surface x y)
             (declare (ignore surface))
             (when (native-tray-cursor-manager tray)
               (unless cursor-device
                 (setf cursor-device
                       (cursor::wp-cursor-shape-manager-v1.get-pointer
                        (native-tray-cursor-manager tray) pointer)))
               (cursor::wp-cursor-shape-device-v1.set-shape cursor-device serial :default))
             (native-pointer-motion tray x y))
            (:leave (serial surface)
             (declare (ignore serial surface))
             (clear-native-hover tray))
            (:motion (time x y)
             (declare (ignore time))
             (native-pointer-motion tray x y))
            (:button (serial time button state)
             (declare (ignore serial time))
             (when (eq state :pressed)
               (native-click tray button (native-tray-x tray) (native-tray-y tray))))
            (:axis (time axis value)
             (declare (ignore time))
             (when (eq axis :vertical-scroll)
               (native-scroll tray (signum value)))))
          (wl:wl-proxy-hooks pointer))))

(defun bind-native-seat (tray registry id version)
  (unless (native-tray-seat tray)
    (let ((seat (wl:wl-registry.bind registry id 'wl:wl-seat (min version 7))))
      (setf (native-tray-seat tray) seat)
      (push (wl:evlambda
              (:capabilities (caps)
               (when (and (member :pointer caps) (not (native-tray-pointer tray)))
                 (bind-native-pointer tray seat))))
            (wl:wl-proxy-hooks seat)))))

(defun connect-native-wayland (tray)
  (let* ((display (wl:wl-display-connect))
         (registry (wl:wl-display.get-registry display))
         (outputs (make-hash-table)))
    (setf (native-tray-display tray) display (native-tray-registry tray) registry)
    (push (wl:evlambda
            (:global (id interface version)
             (cond
               ((string= interface "wl_compositor")
                (setf (native-tray-compositor tray)
                      (wl:wl-registry.bind registry id 'wl:wl-compositor (min version 4))))
               ((string= interface "wl_shm")
                (setf (native-tray-shm tray) (wl:wl-registry.bind registry id 'wl:wl-shm 1)))
               ((string= interface "wl_output")
                (setf (gethash id outputs) (bind-native-output tray registry id version)))
               ((string= interface "wl_seat") (bind-native-seat tray registry id version))
               ((string= interface "wp_cursor_shape_manager_v1")
                (setf (native-tray-cursor-manager tray)
                      (wl:wl-registry.bind registry id 'cursor::wp-cursor-shape-manager-v1 1)))
               ((string= interface "zwlr_layer_shell_v1")
                (setf (native-tray-shell tray)
                      (wl:wl-registry.bind registry id 'layer::zwlr-layer-shell-v1 (min version 4))))))
            (:global-remove (id)
             (let ((output (gethash id outputs)))
               (when output
                 (remhash output (native-tray-outputs tray))
                 (remhash id outputs)
                 (wl:destroy-proxy output)))))
          (wl:wl-proxy-hooks registry))
    (wl:wl-display-roundtrip display)
    (wl:wl-display-roundtrip display)
    (unless (and (native-tray-shell tray) (native-tray-shm tray) (native-tray-compositor tray))
      (error "The Wayland session does not provide layer shell and shared memory"))
    (reconcile-native-output tray)
    (native-source (g-unix-fd-source-new (native-display-fd display) #x19) 'native-wayland-ready)))

(define-alien-callable native-wayland-ready int
    ((fd int) (events unsigned-int) (data system-area-pointer))
  (let ((unused (list fd data))) (declare (ignore unused)))
  (handler-case
      (if (zerop (logand events #x18))
          (let ((display (native-tray-display *native-tray*)))
            (loop while (wl:wl-display-listen display) do (wl:wl-display-dispatch-event display))
            (reconcile-native-output *native-tray*)
            1)
          (progn (g-main-loop-quit (native-tray-loop *native-tray*)) 0))
    (error (condition)
      (report-tray-error condition)
      (g-main-loop-quit (native-tray-loop *native-tray*))
      0)))

(defconstant +native-rate-history-length+ 12)

(defvar *native-sample-result* nil)

(define-alien-callable native-accept-sample int ((data system-area-pointer))
  (let ((unused data)) (declare (ignore unused)))
  (destructuring-bind (tray . sample)
      (sb-thread:with-mutex (*native-lock*) (shiftf *native-sample-result* nil))
    (when (and sample (eq tray *native-tray*))
      (setf (native-tray-sample tray) sample)
      (push (cons (activity-sample-network sample) (activity-sample-disk sample))
            (native-tray-rate-history tray))
      (let ((last (nthcdr (1- +native-rate-history-length+) (native-tray-rate-history tray))))
        (when last (setf (cdr last) nil)))
      (queue-native-paint tray)))
  0)

(defun request-native-sample (tray)
  (unless (and (native-tray-worker tray) (sb-thread:thread-alive-p (native-tray-worker tray)))
    (setf (native-tray-worker tray)
          (sb-thread:make-thread
           (lambda ()
             (handler-case
                 (let ((sample (sample-activity (native-tray-sampler tray))))
                   (when (sb-thread:with-mutex (*native-lock*)
                           (when (eq *native-tray* tray)
                             (setf *native-sample-result* (cons tray sample))))
                     (g-main-context-invoke-full (native-tray-context tray) 0
                                                 (callback 'native-accept-sample)
                                                 (null-pointer) (null-pointer))))
               (error (condition) (report-tray-error condition))))
           :name "nucleotide-tray native sampling"))))

(defun activity-refresh-delay ()
  (if (typep *refresh-delay* '(integer 1 *)) *refresh-delay* 10))

(define-alien-callable native-clock-tick int ((data system-area-pointer))
  (let ((unused data)) (declare (ignore unused)))
  (let* ((tray *native-tray*)
         (previous (sample-state-previous-system (native-tray-sampler tray))))
    (reconcile-native-output tray)
    (queue-native-paint tray)
    (when (or (null previous)
              (>= (- (get-internal-real-time) (system-reading-sampled-at previous))
                  (* (activity-refresh-delay) internal-time-units-per-second)))
      (request-native-sample tray)))
  1)

(define-alien-callable native-first-sample-tick int ((data system-area-pointer))
  (let ((unused data)) (declare (ignore unused)))
  (if (request-native-sample *native-tray*) 0 1))

(define-alien-callable native-stop-loop int ((data system-area-pointer))
  (let ((unused data)) (declare (ignore unused)))
  (g-main-loop-quit (native-tray-loop *native-tray*))
  0)

(define-alien-callable native-indicators-changed int ((data system-area-pointer))
  (let ((unused data)) (declare (ignore unused)))
  (when *native-tray* (queue-native-paint *native-tray*))
  0)

(defun run-native-tray ()
  (handler-case
      (sb-int:with-float-traps-masked (:invalid :divide-by-zero :overflow)
        (load-shared-object "libglib-2.0.so.0")
        (load-shared-object "libgdk_pixbuf-2.0.so.0")
        (let* ((context (g-main-context-new))
               (loop (g-main-loop-new context 0))
               (tray (make-native-tray :context context :loop loop))
               (*native-indicators* (make-tray-indicators)))
          (g-main-context-push-thread-default context)
          (sb-thread:with-mutex (*native-lock*) (setf *native-tray* tray))
          (setf *tray-view* #'native-tray-view-changed)
          (unwind-protect
               (progn
                 (connect-native-wayland tray)
                 (start-status-notifier)
                 (start-tray-indicators
                  *native-indicators*
                  (lambda ()
                    (g-main-context-invoke-full context 0 (callback 'native-indicators-changed)
                                                (null-pointer) (null-pointer))))
                 (request-native-sample tray)
                 (when (> (activity-refresh-delay) 1)
                   (native-source (g-timeout-source-new-seconds 1) 'native-first-sample-tick))
                 (native-source (g-timeout-source-new-seconds 1) 'native-clock-tick)
                 (g-main-loop-run loop))
            (sb-thread:with-mutex (*native-lock*) (setf *native-tray* nil *native-sample-result* nil))
            (stop-tray-indicators *native-indicators*)
            (when (native-tray-worker tray)
              (sb-thread:join-thread (native-tray-worker tray) :default nil))
            (setf *tray-view* nil)
            (stop-status-notifier)
            (clear-native-icon-cache)
            (when (native-tray-display tray)
              (unwind-protect
                   (handler-case (clear-native-surface tray)
                     (error (condition) (report-tray-error condition)))
                (wl:wl-display-disconnect (native-tray-display tray))))
            (g-main-context-pop-thread-default context)
            (g-main-loop-unref loop)
            (g-main-context-unref context))))
    (error (condition) (report-tray-error condition))))

(defun start-tray ()
  "Start the native layer-shell surface and the tray service in Nucleotide."
  (sb-thread:with-mutex (*native-lock*)
    (unless (and *native-thread* (sb-thread:thread-alive-p *native-thread*))
      (setf *native-thread* (sb-thread:make-thread #'run-native-tray :name "nucleotide-tray Wayland")))))

(defun stop-tray ()
  (let ((tray (sb-thread:with-mutex (*native-lock*) *native-tray*)))
    (when tray
      (g-main-context-invoke-full (native-tray-context tray) 0 (callback 'native-stop-loop)
                                  (null-pointer) (null-pointer)))))
