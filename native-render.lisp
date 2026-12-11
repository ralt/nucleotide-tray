(in-package #:nucleotide-tray)

(foreign-pointer-routine gdk-pixbuf-new-from-file-at-scale system-area-pointer
  (file c-string) (width int) (height int) (preserve int) error)
(foreign-pointer-routine gdk-pixbuf-get-width int pixbuf)
(foreign-pointer-routine gdk-pixbuf-get-height int pixbuf)
(foreign-pointer-routine gdk-pixbuf-get-n-channels int pixbuf)
(foreign-pointer-routine gdk-pixbuf-get-rowstride int pixbuf)
(foreign-pointer-routine gdk-pixbuf-get-pixels system-area-pointer pixbuf)
(foreign-pointer-routine g-variant-get-fixed-array system-area-pointer
  value length (element-size unsigned-long))

(defparameter +native-background+ #x11161d)
(defparameter +native-card+ #x1a222d)
(defparameter +native-muted+ #x9daabc)
(defparameter +native-text+ #xe5ebf2)
(defparameter +native-accent+ #x80dbc9)

(defun native-color (rgb)
  (draw:set-source-rgb (/ (ldb (byte 8 16) rgb) 255d0)
                       (/ (ldb (byte 8 8) rgb) 255d0)
                       (/ (ldb (byte 8 0) rgb) 255d0)))

(defun native-rect (x y width height color)
  (native-color color)
  (draw:rectangle x y width height)
  (draw:fill-path))

(defun native-text (text x y &key (size 14) (color +native-text+) bold width monospace)
  (draw:save)
  (unwind-protect
       (progn
         (when width
           (draw:rectangle x (- y size) width (+ size 5))
           (draw:clip))
         (native-color color)
         (draw:select-font-face (if monospace "monospace" "sans")
                                :normal (if bold :bold :normal))
         (draw:set-font-size size)
         (draw:move-to x y)
         (draw:show-text (substitute #\? #\Nul text)))
    (draw:restore)))

(defun native-point-in-rect-p (x y left top width height)
  (and x y (<= left x) (< x (+ left width)) (<= top y) (< y (+ top height))))

(defun native-pointer-in-rect-p (tray x y width height)
  (native-point-in-rect-p (native-tray-x tray) (native-tray-y tray) x y width height))

(defun native-hit (tray name x y width height &optional argument)
  (push (list name x y width height argument) (native-tray-hit-areas tray)))

(defun native-bytes (bytes)
  (cond ((>= bytes 1073741824) (format nil "~,1F GiB" (/ bytes 1073741824d0)))
        ((>= bytes 1048576) (format nil "~,1F MiB" (/ bytes 1048576d0)))
        ((>= bytes 1024) (format nil "~,1F KiB" (/ bytes 1024d0)))
        (t (format nil "~D B" (round bytes)))))

(defun native-memory-used (sample)
  (when (and sample (activity-sample-memory sample) (activity-sample-available sample))
    (* 1024 (- (activity-sample-memory sample) (activity-sample-available sample)))))

(defun native-metric (x y width title value detail &optional fraction)
  (native-rect x y width 100 +native-card+)
  (native-text title (+ x 14) (+ y 23) :size 13 :color +native-muted+ :bold t)
  (native-text value (+ x 14) (+ y 55) :size 26 :bold t)
  (native-text detail (+ x 14) (+ y 77) :size 12 :color +native-muted+)
  (when fraction
    (native-rect (+ x 14) (+ y 87) (- width 28) 4 #x283545)
    (native-rect (+ x 14) (+ y 87) (* (- width 28) (min 1 (max 0 fraction))) 4 +native-accent+)))

(defun native-rate-graph (rates x y width height)
  (let ((peak (loop for pair in rates when pair maximize (max (car pair) (cdr pair)))))
    (native-rect x (+ y (- height 1)) width 1 #x283545)
    (when (and peak (plusp peak))
      (draw:save)
      (unwind-protect
           (loop for series in (list #'cdr #'car)
                 for color in '(#x9fb7f5 #x80dbc9)
                 do (native-color color)
                    (draw:set-line-width 1.5)
                    (loop with connected = nil
                          for pair in rates
                          for index from 0
                          for px = (- (+ x width -1) (* index (/ (- width 2) (1- +native-rate-history-length+))))
                          do (if pair
                                 (let ((py (+ y 1 (* (- height 3) (- 1 (/ (funcall series pair) peak))))))
                                   (if connected (draw:line-to px py) (draw:move-to px py))
                                   (setf connected t))
                                 (setf connected nil)))
                    (draw:stroke))
        (draw:restore)))))

(defun native-rate-metric (x y width title rates history first second)
  (native-metric x y width title
                 (if rates (format nil "~A/s" (native-bytes (car rates))) "…")
                 (if rates (format nil "~A · ~A ~A/s" first second (native-bytes (cdr rates)))
                     (format nil "~A / ~A" first second)))
  (if (>= width 300)
      (native-rate-graph history (+ x 204) (+ y 18) (- width 218) 64)
      (native-rate-graph history (+ x 14) (+ y 81) (- width 28) 14)))

(defun render-native-metrics (tray x y width)
  (let* ((sample (native-tray-sample tray))
         (history (native-tray-rate-history tray))
         (cpu (and sample (activity-sample-cpu sample)))
         (memory (native-memory-used sample))
         (total (and sample (activity-sample-memory sample)))
         (part (/ (- width 12) 2))
         (right (+ x part 12)))
    (native-metric x y part "CPU" (if cpu (format nil "~D%" (round cpu)) "…")
                   "All cores" (and cpu (/ cpu 100)))
    (native-metric right y part "Memory" (if memory (native-bytes memory) "…")
                   (if total (format nil "~A total" (native-bytes (* 1024 total))) "Physical memory")
                   (and memory total (plusp total) (/ memory (* 1024 total))))
    (native-rate-metric x (+ y 112) part "Network" (and sample (activity-sample-network sample))
                        (mapcar #'car history) "Receive" "Send")
    (native-rate-metric right (+ y 112) part "Disk I/O" (and sample (activity-sample-disk sample))
                        (mapcar #'cdr history) "Read" "Write")))

(defun native-process-value (process field &optional memory)
  (ecase field
    (:pid (princ-to-string (process-reading-pid process)))
    (:user (process-reading-user process))
    (:state (process-reading-state process))
    (:cpu (if (process-reading-cpu process) (format nil "~,1F" (process-reading-cpu process)) "—"))
    (:memory (if (and memory (plusp memory))
                 (format nil "~,1F" (/ (* 100d0 (process-reading-rss process)) (* 1024 memory)))
                 "—"))
    (:resident (native-bytes (process-reading-rss process)))
    (:threads (princ-to-string (process-reading-threads process)))
    (:nice (princ-to-string (process-reading-nice process)))
    (:command (process-reading-command process))))

(defun native-process-less-p (sort a b)
  (let ((order (ecase sort
                 (:pid (- (process-reading-pid a) (process-reading-pid b)))
                 (:user (cond ((string-lessp (process-reading-user a) (process-reading-user b)) -1)
                              ((string-greaterp (process-reading-user a) (process-reading-user b)) 1)
                              (t 0)))
                 (:state (cond ((string-lessp (process-reading-state a) (process-reading-state b)) -1)
                               ((string-greaterp (process-reading-state a) (process-reading-state b)) 1)
                               (t 0)))
                 (:cpu (- (or (process-reading-cpu b) -1) (or (process-reading-cpu a) -1)))
                 ((:memory :resident) (- (process-reading-rss b) (process-reading-rss a)))
                 (:threads (- (process-reading-threads b) (process-reading-threads a)))
                 (:nice (- (process-reading-nice a) (process-reading-nice b)))
                 (:command (cond ((string-lessp (process-reading-command a) (process-reading-command b)) -1)
                                 ((string-greaterp (process-reading-command a) (process-reading-command b)) 1)
                                 (t 0))))))
    (if (zerop order)
        (< (process-reading-pid a) (process-reading-pid b))
        (minusp order))))

(defun native-process-rows (tray)
  (let* ((sample (native-tray-sample tray))
         (sort (native-tray-sort tray))
         (key (cons sample sort)))
    (unless (equal key (native-tray-table-key tray))
      (setf (native-tray-table-key tray) key
            (native-tray-rows tray)
            (stable-sort (coerce (and sample (activity-sample-processes sample)) 'vector)
                         (lambda (a b) (native-process-less-p sort a b)))))
    (native-tray-rows tray)))

(defun native-process-panel (tray x y width height)
  (native-rect x y width height +native-card+)
  (let* ((left (+ x 12))
         (rows (native-process-rows tray))
         (table-y (+ y 66))
         (memory (and (native-tray-sample tray) (activity-sample-memory (native-tray-sample tray))))
         (capacity (max 0 (floor (- height 69) 23)))
         (offset (min (native-tray-scroll tray) (max 0 (- (length rows) capacity))))
         (columns '(("PID" :pid 64) ("User" :user 82) ("S" :state 28)
                    ("CPU %" :cpu 62) ("RAM %" :memory 62) ("RES" :resident 83)
                    ("THR" :threads 44) ("NI" :nice 42) ("Command" :command nil))))
    (setf (native-tray-scroll tray) offset)
    (native-text (format nil "Processes  ~D" (length rows)) left (+ y 27) :bold t)
    (native-rect left (+ y 43) (- width 24) 23 #x253245)
    (loop with cx = left
          for (title field requested) in columns
          for cell-width = (or requested (max 0 (- (+ x width -12) cx)))
          while (< cx (+ x width -12))
          do (native-hit tray :sort cx (+ y 43) cell-width 23 field)
             (native-text title (+ cx 6) (+ y 59) :size 12 :bold t
                          :color (if (eq field (native-tray-sort tray)) +native-accent+ +native-text+))
             (incf cx cell-width))
    (loop for index from offset below (min (length rows) (+ offset capacity))
          for row-y = (+ table-y (* (- index offset) 23))
          for row = (aref rows index)
          do (native-rect left row-y (- width 24) 23
                          (if (evenp index) #x151c26 #x1d2735))
             (loop with cx = left
                   for (_ field requested) in columns
                   for cell-width = (or requested (max 0 (- (+ x width -12) cx)))
                   while (< cx (+ x width -12))
                   do (native-text (native-process-value row field memory) (+ cx 6) (+ row-y 16)
                                   :size 12 :monospace t
                                   :width (- (min cell-width (- (+ x width -12) cx)) 8)
                                   :color (case field (:cpu +native-accent+) (:memory #xc4b0fe)
                                                (otherwise +native-text+)))
                      (incf cx cell-width)))
    (native-hit tray :table x table-y width (max 0 (- height 66)))))

(draw::define-flexible (native-calendar-text-extents context text)
  ;; CL-Cairo2's text-extents uses a deprecated CFFI struct type spelling.
  (cffi:with-foreign-object (extents '(:struct draw::cairo_text_extents_t))
    (draw::cairo_text_extents context text extents)
    (cffi:with-foreign-slots ((draw::x_bearing draw::y_bearing draw::width draw::height)
                             extents (:struct draw::cairo_text_extents_t))
      (values draw::x_bearing draw::y_bearing draw::width draw::height))))

(defun native-calendar-label (text x y size &key (color +native-text+) bold)
  (draw:save)
  (unwind-protect
       (progn
         (native-color color)
         (draw:select-font-face "sans" :normal (if bold :bold :normal))
         (draw:set-font-size size)
         (multiple-value-bind (left top width height) (native-calendar-text-extents text)
           (draw:move-to (- x left (/ width 2)) (- y top (/ height 2))))
         (draw:show-text text))
    (draw:restore)))

(defun native-calendar (tray x y width)
  (multiple-value-bind (second minute hour day month year) (get-decoded-time)
    (declare (ignore second minute hour))
    (unless (native-tray-month tray)
      (setf (native-tray-month tray) month (native-tray-year tray) year))
    (let* ((show-month (native-tray-month tray))
           (show-year (native-tray-year tray))
           (names #("January" "February" "March" "April" "May" "June"
                    "July" "August" "September" "October" "November" "December"))
           (first (encode-universal-time 0 0 12 1 show-month show-year 0))
           (weekday (nth-value 6 (decode-universal-time first 0)))
           (cell (/ width 7))
           (day-size (min 15 (floor cell 5/4)))
           (highlight-radius (min 17 (floor (- cell 2) 2))))
      (native-text (format nil "~A ~D" (aref names (1- show-month)) show-year)
                   (+ x 26) (+ y 16) :size 14 :bold t :width (- width 50))
      (native-text "‹" (+ x 5) (+ y 16) :bold t)
      (native-text "›" (+ x width -18) (+ y 16) :bold t)
      (native-hit tray :month x y 24 24 -1)
      (native-hit tray :month (+ x width -26) y 26 24 1)
      (loop for name in '("Mo" "Tu" "We" "Th" "Fr" "Sa" "Su")
            for column from 0
            do (native-calendar-label name (+ x (* (+ column 1/2) cell)) (+ y 36)
                                      (min 13 day-size) :color +native-muted+))
      (loop for n from 1 to 31
            for day-time = (+ first (* 86400 (1- n)))
            while (= (nth-value 4 (decode-universal-time day-time 0)) show-month)
            for cell-index = (+ weekday (1- n))
            for cx = (round (+ x (* (+ (mod cell-index 7) 1/2) cell)))
            for cy = (+ y 60 (* (floor cell-index 7) 26))
            for today = (and (= show-month month) (= show-year year) (= n day))
            do (when today
                 (native-color #x315d5b)
                 (draw:new-sub-path)
                 (draw:arc cx cy highlight-radius 0 (* 2 pi))
                 (draw:fill-path))
               (native-calendar-label (princ-to-string n) cx cy day-size :bold today)))))

(defun native-time-panel (tray x y width height)
  (native-rect x y width (min height (+ 354 (* 26 (length *world-clocks*)))) +native-card+)
  (multiple-value-bind (time date) (time-text)
    (native-text "Local time" (+ x 14) (+ y 23) :size 13 :color +native-muted+ :bold t)
    (native-text time (+ x 14) (+ y 73) :size 40 :bold t :width (- width 28))
    (native-text date (+ x 14) (+ y 94) :size 15 :color +native-muted+))
  (native-calendar tray (+ x 14) (+ y 111) (- width 28))
  (unless (equal *world-clocks* (native-tray-world-settings tray))
    (setf (native-tray-world-settings tray) (copy-tree *world-clocks*)
          (native-tray-world-zones tray)
          (loop for (title name) in *world-clocks*
                collect (cons title (glib:make-identifier-time-zone :identifier name)))))
  (when *world-clocks*
    (native-text "World clocks" (+ x 14) (+ y 339) :bold t)
    (loop for (city . zone) in (native-tray-world-zones tray)
          for offset from 363 by 26
          while (< offset height)
          do (native-text city (+ x 14) (+ y offset) :size 13 :color +native-muted+
                          :width (- width 115))
             (native-text (if zone (glib:date-time-format (glib:make-now-date-time :tz zone) "%H:%M:%S") "—")
                          (+ x width -90) (+ y offset) :size 14 :monospace t))))

(defun render-from-pixels (width height target-x target-y size get-rgba)
  (cffi:with-foreign-object (data :uint8 (* width height 4))
    (dotimes (index (* width height))
      (multiple-value-bind (red green blue alpha) (funcall get-rgba index)
        (let ((pixel (logior (ash alpha 24) (ash (round (* red alpha) 255) 16)
                             (ash (round (* green alpha) 255) 8) (round (* blue alpha) 255))))
          (setf (cffi:mem-aref data :uint32 index) pixel))))
    (draw:with-surface (source (draw:create-image-surface-for-data data :argb32 width height (* width 4))
                              :destroy t)
      (draw:save)
      (unwind-protect
           (progn
             (draw:translate target-x target-y)
             (draw:scale (/ size width) (/ size height))
             (draw:set-source-surface source 0 0)
             (draw:paint))
        (draw:restore)
        ;; Replacing the source before freeing DATA releases Cairo's reference.
        (native-color +native-text+)))))

(defvar *native-icon-paths* (make-hash-table :test #'equal))

(defun native-probe-icon (name directories)
  (loop for directory in directories
        thereis (loop for size in '("" "24x24" "22x22" "32x32" "scalable" "symbolic" "48x48" "16x16")
                      thereis (loop for kind in '("" "status" "apps" "devices" "actions")
                                    thereis (loop for extension in '("png" "svg")
                                                  for path = (merge-pathnames
                                                              (format nil "~{~A/~}~A.~A"
                                                                      (remove "" (list size kind) :test #'equal)
                                                                      name extension)
                                                              directory)
                                                  thereis (probe-file path))))))

(defun native-find-icon (name theme-path)
  (let ((key (cons name theme-path)))
    (multiple-value-bind (cached present-p) (gethash key *native-icon-paths*)
      (if present-p
          cached
          (setf (gethash key *native-icon-paths*)
                (cond
                  ((uiop:absolute-pathname-p (pathname name)) (probe-file name))
                  ((not (find #\/ name))
                   (let ((directories
                           (append (when theme-path (list (uiop:ensure-directory-pathname theme-path)))
                                   '(#P"/usr/share/pixmaps/" #P"/usr/share/icons/hicolor/"
                                     #P"/usr/share/icons/Adwaita/"))))
                     (or (native-probe-icon name directories)
                         (unless (uiop:string-suffix-p name "-symbolic")
                           (native-probe-icon (concatenate 'string name "-symbolic") directories))
                         (native-probe-icon name '(#P"/usr/share/icons/gnome/"))
                         ;; Adwaita has status icons but lacks this older app icon.
                         (when (string= name "system-software-update")
                           (native-probe-icon "software-update-available-symbolic" directories)))))))))))

(defvar *native-icon-pixbufs* (make-hash-table :test #'equal))

(defun clear-native-icon-cache ()
  (maphash (lambda (key pointer)
             (declare (ignore key))
             (unless (pointer-null-p pointer) (g-object-unref pointer)))
           *native-icon-pixbufs*)
  (clrhash *native-icon-pixbufs*)
  (clrhash *native-icon-paths*))

(defun native-render-named-icon (file x y size)
  (let* ((key (cons file size))
         (image (or (gethash key *native-icon-pixbufs*)
                    (setf (gethash key *native-icon-pixbufs*)
                          (gdk-pixbuf-new-from-file-at-scale (namestring file) size size 1
                                                           (null-pointer))))))
    (unless (pointer-null-p image)
      (let* ((width (gdk-pixbuf-get-width image))
                  (height (gdk-pixbuf-get-height image))
                  (channels (gdk-pixbuf-get-n-channels image))
                  (stride (gdk-pixbuf-get-rowstride image))
                  (pixels (gdk-pixbuf-get-pixels image))
                  (symbolic (search "-symbolic" (file-namestring file))))
             (render-from-pixels
              width height x y size
              (lambda (index)
                (multiple-value-bind (row column) (floor index width)
                  (let* ((offset (+ (* row stride) (* column channels)))
                         (alpha (if (= channels 4) (sb-sys:sap-ref-8 pixels (+ offset 3)) 255)))
                    (if symbolic
                        (values (ldb (byte 8 16) +native-text+) (ldb (byte 8 8) +native-text+)
                                (ldb (byte 8 0) +native-text+) alpha)
                        (values (sb-sys:sap-ref-8 pixels offset)
                                (sb-sys:sap-ref-8 pixels (+ offset 1))
                                (sb-sys:sap-ref-8 pixels (+ offset 2)) alpha))))))
        t))))

(defun native-render-pixmap (props property x y size)
  (with-variant (images (g-variant-lookup-value props property (null-pointer)))
    (when (variant-type-p images "a(iiay)")
      (loop for index below (g-variant-n-children images)
            thereis
            (with-variant (image (g-variant-get-child-value images index))
              (with-variant (w (g-variant-get-child-value image 0))
                (with-variant (h (g-variant-get-child-value image 1))
                  (let ((width (g-variant-get-int32 w)) (height (g-variant-get-int32 h)))
                    (when (and (<= 1 width 512) (<= 1 height 512))
                      (with-variant (bytes (g-variant-get-child-value image 2))
                        (with-alien ((length unsigned-long))
                          (let ((pixels (g-variant-get-fixed-array bytes (alien-sap (addr length)) 1)))
                            (when (= length (* 4 width height))
                              (render-from-pixels
                               width height x y size
                               (lambda (pixel)
                                 (let ((offset (* 4 pixel)))
                                   (values (sb-sys:sap-ref-8 pixels (+ offset 1))
                                           (sb-sys:sap-ref-8 pixels (+ offset 2))
                                           (sb-sys:sap-ref-8 pixels (+ offset 3))
                                           (sb-sys:sap-ref-8 pixels offset)))))
                              t)))))))))))))

(defun native-visible-tray-items ()
  (sort (loop for item being the hash-values of *tray-items*
              when (and (tray-item-properties item)
                        (not (equal (property-string (tray-item-properties item) "Status") "Passive")))
                collect item)
        #'string< :key #'tray-item-address))

(defconstant +native-indicator-width+ 76)

(defun native-volume-icon (volume)
  (let ((percent (tray-volume-percent volume)))
    (cond ((or (tray-volume-muted-p volume) (zerop percent)) "audio-volume-muted-symbolic")
          ((< percent 34) "audio-volume-low-symbolic")
          ((< percent 67) "audio-volume-medium-symbolic")
          (t "audio-volume-high-symbolic"))))

(defun render-native-indicator (tray x kind reading percent icon fallback &optional dim)
  (let ((width +native-indicator-width+)
        (color (if dim +native-muted+ +native-text+)))
    (native-hit tray kind x 18 width 46 reading)
    (when (native-pointer-in-rect-p tray x 18 width 46)
      (native-rect x 18 width 46 #x29384b))
    (let ((path (native-find-icon icon nil)))
      (unless (and path (native-render-named-icon path (+ x 6) 32 18))
        (native-text fallback (+ x 5) 45 :size 11 :color color)))
    (native-text (format nil "~D%" percent) (+ x 29) 46 :size 13 :color color :width 46)))

(defun render-native-tray-icons (tray width)
  (multiple-value-bind (volume battery)
      (sb-thread:with-mutex ((tray-indicators-lock *native-indicators*))
        (values (tray-indicators-volume *native-indicators*)
                (tray-indicators-battery *native-indicators*)))
    (render-native-tray-row tray width volume battery)))

(defun render-native-package-icon (x y icon-name attention)
  (let* ((urgent (equal icon-name "software-update-urgent"))
         (pending (or urgent attention (equal icon-name "software-update-available"))))
    (draw:save)
    (unwind-protect
         (progn
           (draw:translate x y)
           (native-color (cond (urgent #xf0aa79) (pending +native-accent+) (t +native-text+)))
           (draw:set-line-width 1.6)
           (draw:move-to 1 6)
           (draw:line-to 4 2)
           (draw:line-to 16 2)
           (draw:line-to 19 6)
           (draw:line-to 19 18)
           (draw:line-to 1 18)
           (draw:close-path)
           (draw:move-to 1 6)
           (draw:line-to 19 6)
           (draw:move-to 10 2)
           (draw:line-to 10 6)
           (when pending
             (draw:move-to 10 9)
             (draw:line-to 10 14)
             (draw:move-to 7 11)
             (draw:line-to 10 14)
             (draw:line-to 13 11))
           (draw:stroke))
      (draw:restore))))

(defun render-native-tray-row (tray width volume battery)
  (let* ((items (native-visible-tray-items))
         (items-width (* 38 (length items)))
         (row-width (+ items-width (* +native-indicator-width+ (+ (if volume 1 0) (if battery 1 0)))))
         (start (- width 26 row-width)))
    (when (plusp row-width)
      (native-rect (- start 5) 18 (+ row-width 9) 46 +native-card+))
    (loop for item in items
          for x from start by 38
          for props = (tray-item-properties item)
          for attention = (equal (property-string props "Status") "NeedsAttention")
          for icon-name = (or (and attention (property-string props "AttentionIconName"))
                             (property-string props "IconName"))
          for updater = (equal (property-string props "Id") +package-updater-id+)
          for path = (and (not updater) icon-name
                          (native-find-icon icon-name (property-string props "IconThemePath")))
          do (native-hit tray :item x 18 38 46 item)
             (when (native-pointer-in-rect-p tray x 18 38 46)
               (native-rect x 18 38 46 #x29384b))
             (if updater
                 (render-native-package-icon (+ x 9) 31 icon-name attention)
                 (unless (or (and path (native-render-named-icon path (+ x 7) 29 24))
                             (and attention (native-render-pixmap props "AttentionIconPixmap" (+ x 7) 29 24))
                             (native-render-pixmap props "IconPixmap" (+ x 7) 29 24))
                   (native-text (subseq (or (property-string props "Title") "?") 0 1)
                                (+ x 11) 48 :bold t :color +native-accent+))))
    (let ((x (+ start items-width)))
      (when volume
        (render-native-indicator tray x :volume volume (tray-volume-percent volume)
                                 (native-volume-icon volume) "Vol" (tray-volume-muted-p volume))
        (incf x +native-indicator-width+))
      (when battery
        (let ((icon (tray-battery-icon battery)))
          (render-native-indicator tray x :battery battery (tray-battery-percent battery)
                                   (if (and icon (native-find-icon icon nil)) icon "battery-symbolic")
                                   "Bat"))))))

(defun native-menu-label (label)
  (with-output-to-string (text)
    (loop for index below (length label)
          do (when (and (char= (char label index) #\_)
                        (< (1+ index) (length label)))
               (incf index))
             (write-char (char label index) text))))

(defun native-read-menu-level (node &optional (depth 0))
  (with-variant (children (g-variant-get-child-value node 2))
    (loop for index below (min 120 (g-variant-n-children children))
          for item =
          (with-variant (wrapper (g-variant-get-child-value children index))
            (with-variant (entry (g-variant-get-variant wrapper))
              (when (variant-type-p entry "(ia{sv}av)")
                (with-variant (properties (g-variant-get-child-value entry 1))
                  (when (property-boolean properties "visible" t)
                    (with-variant (id (g-variant-get-child-value entry 0))
                      (with-variant (toggle (g-variant-lookup-value properties "toggle-state" (null-pointer)))
                        (let ((name (property-string properties "label")))
                          (when (and name (not (equal (property-string properties "type") "separator")))
                            (let ((label (native-menu-label name)))
                              (make-native-menu-entry
                               :id (g-variant-get-int32 id)
                               :enabled (property-boolean properties "enabled" t)
                               :text (if (and (variant-type-p toggle "i") (= 1 (g-variant-get-int32 toggle)))
                                         (concatenate 'string "✓ " label) label)
                               :children (when (< depth 12) (native-read-menu-level entry (1+ depth))))))))))))))
          when item collect item)))

(defun close-native-menu (tray)
  (setf (native-tray-menu-stack tray) nil
        (native-tray-menu-scroll tray) 0
        (native-tray-menu-item tray) nil
        (native-tray-menu-path tray) nil)
  (queue-native-paint tray))

(defun show-native-menu (item)
  (let* ((tray *native-tray*)
         (path (item-menu-path item)))
    (if path
        (progn
          (close-native-menu tray)
          (setf (native-tray-menu-item tray) item (native-tray-menu-path tray) path)
          (request-item-menu item path
                             (lambda (reply)
                               (when (and (eq tray *native-tray*)
                                          (eq item (native-tray-menu-item tray))
                                          (variant-type-p reply "(u(ia{sv}av))"))
                                 (with-variant (root (g-variant-get-child-value reply 1))
                                   (setf (native-tray-menu-stack tray) (list (native-read-menu-level root)))
                                   (queue-native-paint tray))))))
        (item-call item "ContextMenu"))))

(defun render-native-menu (tray width height)
  (when (native-tray-menu-stack tray)
    (let* ((entries (first (native-tray-menu-stack tray)))
           (back (rest (native-tray-menu-stack tray)))
           (x (max 22 (- width 342)))
           (y 64))
      (when back
        (native-rect x y 320 30 (if (native-pointer-in-rect-p tray x y 320 30) #x385269 #x29384b))
        (native-text "‹ Back" (+ x 12) (+ y 20) :bold t)
        (native-hit tray :back x y 320 30)
        (incf y 30))
      (let ((capacity (max 0 (floor (- height y) 29))))
        (setf (native-tray-menu-scroll tray)
              (min (native-tray-menu-scroll tray) (max 0 (- (length entries) capacity)))))
      (native-hit tray :menu-body x y 320 (min (- height y) (* 29 (length entries))))
      (loop for entry in (nthcdr (native-tray-menu-scroll tray) entries)
            while (<= (+ y 29) height)
            for enabled = (native-menu-entry-enabled entry)
            do (native-rect x y 320 29
                            (if (and enabled (native-pointer-in-rect-p tray x y 320 29))
                                #x385269 #x29384b))
               (native-text (native-menu-entry-text entry) (+ x 12) (+ y 20) :width 280
                            :color (if enabled +native-text+ +native-muted+))
               (when (native-menu-entry-children entry)
                 (native-text "›" (+ x 299) (+ y 20)))
               (when enabled (native-hit tray :menu x y 320 29 entry))
               (incf y 29)))))

(defun native-hit-at (tray x y)
  (find-if (lambda (hit)
             (destructuring-bind (name left top width height argument) hit
               (declare (ignore name argument))
               (native-point-in-rect-p x y left top width height)))
           (native-tray-hit-areas tray)))

(defun native-hover-target (tray)
  (let ((hit (native-hit-at tray (native-tray-x tray) (native-tray-y tray))))
    (case (first hit)
      ((:item :menu) (sixth hit))
      ((:back :volume :battery) (first hit)))))

(defun native-pointer-motion (tray x y)
  (setf (native-tray-x tray) x (native-tray-y tray) y)
  (let ((target (native-hover-target tray)))
    (unless (eq target (native-tray-hover tray))
      (setf (native-tray-hover tray) target)
      (queue-native-paint tray))))

(defun native-item-tooltip (item)
  (let ((properties (and (tray-item-p item) (tray-item-properties item))))
    (when (and properties (tray-item-registered-p item))
      (with-variant (tip (g-variant-lookup-value properties "ToolTip" (null-pointer)))
        (or (and (variant-type-p tip "(sa(iiay)ss)")
                 (let ((title (child-string tip 2)))
                   (when (plusp (length title)) title)))
            (property-string properties "Title"))))))

(defun native-battery-duration (seconds)
  (when (and seconds (plusp seconds))
    (multiple-value-bind (hours minutes) (floor (floor seconds 60) 60)
      (if (plusp hours) (format nil "~Dh~2,'0Dm" hours minutes) (format nil "~Dm" minutes)))))

(defun native-battery-tooltip (battery)
  (let ((percent (tray-battery-percent battery)))
    (case (tray-battery-state battery)
      (1 (format nil "Battery: ~D% (charging~@[, ~A until full~])"
                 percent (native-battery-duration (tray-battery-time-to-full battery))))
      (2 (format nil "Battery: ~D%~@[ (~A remaining)~]"
                 percent (native-battery-duration (tray-battery-time-to-empty battery))))
      (4 (format nil "Battery: ~D% (full)" percent))
      (otherwise (format nil "Battery: ~D%" percent)))))

(defun render-native-tooltip (tray width)
  (unless (native-tray-menu-stack tray)
    (let* ((hover (native-tray-hover tray))
           (reading (sixth (native-hit-at tray (native-tray-x tray) (native-tray-y tray))))
           (label (case hover
                    (:battery (native-battery-tooltip reading))
                    (:volume (format nil "Volume: ~D%~:[~; (muted)~]"
                                     (tray-volume-percent reading) (tray-volume-muted-p reading)))
                    (otherwise (native-item-tooltip hover)))))
      (when label
        (let* ((tooltip-width (min (- width 20) (if (eq hover :battery) 300 228)))
               (x (max 10 (min (- width tooltip-width 10) (- (native-tray-x tray) 80)))))
          (native-rect x 67 tooltip-width 29 #x29384b)
          (native-text label (+ x 10) 86 :size 13 :width (- tooltip-width 20)))))))

(defun native-click (tray button x y)
  (let* ((hit (native-hit-at tray x y)) (type (first hit)) (argument (sixth hit)))
    (case type
      (:item (case button (272 (activate-tray-item argument #'show-native-menu))
                          (273 (show-native-menu argument))
                          (274 (item-call argument "SecondaryActivate"))))
      (:menu (when (= button 272)
               (if (native-menu-entry-children argument)
                   (progn
                     (push (native-menu-entry-children argument) (native-tray-menu-stack tray))
                     (setf (native-tray-menu-scroll tray) 0))
                   (progn
                     (menu-click (native-tray-menu-item tray) (native-tray-menu-path tray)
                                 (native-menu-entry-id argument))
                     (close-native-menu tray)))))
      (:back (pop (native-tray-menu-stack tray)) (setf (native-tray-menu-scroll tray) 0))
      (otherwise
       (close-native-menu tray)
       (case type
         (:sort (setf (native-tray-sort tray) argument (native-tray-scroll tray) 0))
         (:volume
          (when (= button 272)
            (request-tray-volume *native-indicators* :mute)))
         (:month
          (let ((month (+ (native-tray-month tray) argument)))
            (cond ((zerop month)
                   (setf (native-tray-month tray) 12)
                   (decf (native-tray-year tray)))
                  ((> month 12)
                   (setf (native-tray-month tray) 1)
                   (incf (native-tray-year tray)))
                  (t (setf (native-tray-month tray) month))))))))
    (queue-native-paint tray)))

(defun native-scroll (tray amount)
  (unless (zerop amount)
    (let ((step (* 3 (round amount))))
      (case (first (native-hit-at tray (native-tray-x tray) (native-tray-y tray)))
        (:volume
         (request-tray-volume *native-indicators* (if (minusp amount) :louder :quieter)))
        (:table
         (setf (native-tray-scroll tray) (max 0 (+ (native-tray-scroll tray) step)))
         (queue-native-paint tray))
        ((:menu :menu-body :back)
         (setf (native-tray-menu-scroll tray) (max 0 (+ (native-tray-menu-scroll tray) step)))
         (queue-native-paint tray))))))

(defun native-tray-view-changed (event item)
  (when *native-tray*
    (when (and (eq event :remove) (eq item (native-tray-menu-item *native-tray*)))
      (close-native-menu *native-tray*))
    (queue-native-paint *native-tray*)))

(defun render-native-dashboard (tray)
  (let* ((width (native-tray-width tray))
         (height (native-tray-height tray))
         (margin 22)
         (top 82)
         (sidebar-width (min 286 (floor width 3)))
         (main-width (- width (* 3 margin) sidebar-width)))
    (setf (native-tray-hit-areas tray) nil)
    (native-rect 0 0 width height +native-background+)
    (native-text "System activity" margin 47 :size 28 :bold t)
    (native-text (format nil "Updates every ~D second~:P" (activity-refresh-delay))
                 margin 66 :size 12 :color +native-muted+)
    (when (and (> width 450) (> height 330))
      (render-native-metrics tray margin top main-width)
      (native-process-panel tray margin (+ top 225) main-width (max 48 (- height top 225 margin)))
      (native-time-panel tray (+ (* 2 margin) main-width) top sidebar-width (- height top margin)))
    (render-native-tray-icons tray width)
    (render-native-menu tray width height)
    (setf (native-tray-hover tray) (native-hover-target tray))
    (render-native-tooltip tray width)))
