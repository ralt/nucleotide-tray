(in-package #:nucleotide-tray)

(defstruct process-table model search sort count
  (cells (make-hash-table :test #'equal)) (next-cell 0) rows (visible #()) total-memory)
(defstruct process-cell item label field text)

(defun bytes-text (bytes)
  (cond ((>= bytes 1073741824) (format nil "~,1F GiB" (/ bytes 1073741824d0)))
        ((>= bytes 1048576) (format nil "~,1F MiB" (/ bytes 1048576d0)))
        ((>= bytes 1024) (format nil "~,1F KiB" (/ bytes 1024d0)))
        (t (format nil "~D B" (round bytes)))))

(defun process-field-text (row field memory)
  (ecase field
    (:pid (princ-to-string (process-reading-pid row)))
    (:user (process-reading-user row))
    (:state (process-reading-state row))
    (:cpu (if (process-reading-cpu row) (format nil "~,1F" (process-reading-cpu row)) "—"))
    (:memory (if (and memory (plusp memory))
                 (format nil "~,1F" (/ (* 100d0 (process-reading-rss row)) (* 1024 memory)))
                 "—"))
    (:resident (bytes-text (process-reading-rss row)))
    (:threads (princ-to-string (process-reading-threads row)))
    (:nice (princ-to-string (process-reading-nice row)))
    (:command (process-reading-command row))))

(defun show-process-cell (table cell)
  (let* ((index (gir:property (process-cell-item cell) "position"))
         (visible (process-table-visible table)))
    (when (< index (length visible))
      (let* ((field (process-cell-field cell))
             (text (process-field-text (aref visible index) field (process-table-total-memory table)))
             (label (process-cell-label cell)))
        (unless (equal text (process-cell-text cell))
          (setf (process-cell-text cell) text
                (gtk:label-text label) text)
          (when (eq field :command)
            (setf (gtk:widget-tooltip-text label) text)))))))

(defun process-matches-p (row search)
  (or (zerop (length search))
      (search search (process-reading-command row) :test #'char-equal)
      (search search (process-reading-user row) :test #'char-equal)
      (search search (princ-to-string (process-reading-pid row)))))

(defun process-order (mode left right)
  (let* ((a (process-reading-pid left)) (b (process-reading-pid right))
         (result (case mode
                   (0 (- (or (process-reading-cpu right) -1) (or (process-reading-cpu left) -1)))
                   (1 (- (process-reading-rss right) (process-reading-rss left)))
                   (2 (- a b))
                   (3 (let ((x (process-reading-command left)) (y (process-reading-command right)))
                        (cond ((string-lessp x y) -1)
                              ((string-greaterp x y) 1)
                              (t 0))))
                   (otherwise 0))))
    (if (zerop result) (< a b) (minusp result))))

(defun refresh-process-table (table)
  (let* ((query (string-trim " " (gtk:editable-text (process-table-search table))))
         (mode (gtk:drop-down-selected (process-table-sort table)))
         (rows (process-table-rows table))
         (visible (coerce (stable-sort (loop for row in rows
                                            when (process-matches-p row query) collect row)
                                      (lambda (a b) (process-order mode a b)))
                          'vector))
         (model (process-table-model table))
         (current (gio:list-model-n-items model))
         (count (length visible)))
    (setf (process-table-visible table) visible)
    ;; Model entries represent positions. Keeping old slots lets GTK retain its
    ;; visible list items and scroll position when the processes are reordered.
    (cond
      ((< current count)
       (gtk:string-list-splice model current 0 (make-list (- count current) :initial-element "")))
      ((> current count)
       (gtk:string-list-splice model count (- current count) nil)))
    (maphash (lambda (name cell) (declare (ignore name)) (show-process-cell table cell))
             (process-table-cells table))
    (setf (gtk:label-text (process-table-count table))
          (if (and (null rows) (not (process-table-total-memory table)))
              "Collecting…"
              (format nil "~D / ~D" count (length rows))))))

(defun process-column (table title field width)
  (let* ((factory (gtk:make-signal-list-item-factory))
         (ellipsize (gir:nget (gir:require-namespace "Pango") "EllipsizeMode" :end))
         (column (gtk:make-column-view-column :title title :factory factory)))
    (connect-dashboard-signal factory "setup"
                 (lambda (factory item)
                   (declare (ignore factory))
                   (let ((label (gtk:make-label :str "")))
                     (setf (gtk:label-xalign label) 0.0
                           (gtk:widget-name label) (format nil "cell-~D" (incf (process-table-next-cell table)))
                           (gtk:label-ellipsize label) ellipsize
                           (gir:property item "child") label)
                     (gtk:widget-add-css-class label "process-cell")
                     (case field
                       (:cpu (gtk:widget-add-css-class label "process-cpu"))
                       (:memory (gtk:widget-add-css-class label "process-memory"))))))
    (connect-dashboard-signal factory "bind"
                 (lambda (factory item)
                   (declare (ignore factory))
                   (let* ((label (gir:property item "child"))
                          (name (gtk:widget-name label))
                          (cell (make-process-cell :item item :label label :field field)))
                     (setf (gethash name (process-table-cells table)) cell)
                     (show-process-cell table cell))))
    (connect-dashboard-signal factory "unbind"
                 (lambda (factory item)
                   (declare (ignore factory))
                   (remhash (gtk:widget-name (gir:property item "child"))
                            (process-table-cells table))))
    (setf (gtk:column-view-column-fixed-width column) width
          (gtk:column-view-column-resizable-p column) t
          (gtk:column-view-column-expand-p column) (eq field :command))
    column))

(defun make-process-panel ()
  (let* ((panel (vertical-box 12))
         (header (horizontal-box 12))
         (model (gtk:make-string-list :strings nil))
         (search (gtk:make-search-entry))
         (sort (gtk:make-drop-down :strings '("CPU" "Memory" "PID" "Command")))
         (count (gtk:make-label :str "Collecting…"))
         (table (make-process-table :model model :search search :sort sort :count count))
         (view (gtk:make-column-view :model (gtk:make-no-selection :model model)))
         (scroll (gtk:make-scrolled-window)))
    (gtk:widget-add-css-class panel "card")
    (gtk:widget-add-css-class view "process-table")
    (setf (gtk:widget-vexpand-p panel) t
          (gtk:widget-vexpand-p scroll) t
          (gtk:scrolled-window-min-content-height scroll) 240
          (gtk:scrolled-window-child scroll) view
          (gtk:widget-hexpand-p search) t
          (gtk:search-entry-placeholder-text search) "Filter by command, user, or PID"
          (gtk:widget-tooltip-text sort) "Sort processes by"
          (gtk:widget-tooltip-text count) "Matching processes / total processes")
    (label header "Processes" "section-title")
    (gtk:widget-add-css-class count "quiet")
    (gtk:box-append header count)
    (gtk:box-append header search)
    (gtk:box-append header sort)
    (gtk:box-append panel header)
    (label panel "CPU 100% = one core · RES = resident memory" "quiet")
    (dolist (definition '(("PID" :pid 64) ("User" :user 82) ("S" :state 32)
                          ("CPU %" :cpu 72) ("RAM %" :memory 72) ("RES" :resident 94)
                          ("THR" :threads 52) ("NI" :nice 42) ("Command" :command 245)))
      (gtk:column-view-append-column view (apply #'process-column table definition)))
    (gtk:box-append panel scroll)
    (connect-dashboard-signal search "search-changed"
                 (lambda (widget) (declare (ignore widget)) (refresh-process-table table)))
    (connect-dashboard-signal sort "notify::selected"
                 (lambda (widget parameter) (declare (ignore widget parameter))
                   (refresh-process-table table)))
    (values panel table)))

(defstruct metric value detail bar)

(defun metric-card (title &optional meter)
  (let* ((box (vertical-box 6))
         (caption (label box title "metric-title"))
         (value (label box "—" "metric-value"))
         (detail (label box "" "quiet"))
         (bar (when meter (gtk:make-level-bar :min-value 0d0 :max-value 1d0))))
    (declare (ignore caption))
    (gtk:widget-add-css-class box "card")
    (setf (gtk:widget-hexpand-p box) t)
    (when bar (gtk:box-append box bar))
    (values box (make-metric :value value :detail detail :bar bar))))

(defstruct activity-view cpu memory network disk table (state (make-sample-state)) worker)

(defun make-activity-panel ()
  (let* ((panel (vertical-box 14))
         (grid (gtk:make-grid))
         (view (make-activity-view)))
    (setf (gtk:widget-hexpand-p panel) t
          (gtk:widget-vexpand-p panel) t
          (gtk:grid-column-homogeneous-p grid) t
          (gtk:grid-column-spacing grid) 14
          (gtk:grid-row-spacing grid) 14)
    (loop for (title meter setter) in
          '(("CPU" t (setf activity-view-cpu))
            ("Memory" t (setf activity-view-memory))
            ("Network" nil (setf activity-view-network))
            ("Disk I/O" nil (setf activity-view-disk)))
          for index from 0
          do (multiple-value-bind (card metric) (metric-card title meter)
               (funcall (fdefinition setter) metric view)
               (gtk:grid-attach grid card (mod index 2) (floor index 2) 1 1)))
    (gtk:box-append panel grid)
    (multiple-value-bind (widget table) (make-process-panel)
      (setf (activity-view-table view) table)
      (gtk:box-append panel widget))
    (values panel view)))

(defun update-metric (metric value detail &optional fraction)
  (setf (gtk:label-text (metric-value metric)) value
        (gtk:label-text (metric-detail metric)) detail)
  (when (metric-bar metric)
    (setf (gtk:level-bar-value (metric-bar metric)) (or fraction 0d0))))

(defun update-rates (metric rates first second)
  (update-metric metric
                 (if rates (format nil "~A/s" (bytes-text (car rates))) "—")
                 (if rates (format nil "~A · ~A ~A/s" first second (bytes-text (cdr rates)))
                     (format nil "~A / ~A" first second))))

(defun update-activity-view (view sample)
  (let* ((cpu (activity-sample-cpu sample))
         (memory (activity-sample-memory sample))
         (available (activity-sample-available sample))
         (used (and memory available (- memory available)))
         (table (activity-view-table view)))
    (update-metric (activity-view-cpu view) (if cpu (format nil "~D%" (round cpu)) "—") "All cores"
                   (when cpu (/ (min 100d0 cpu) 100d0)))
    (update-metric (activity-view-memory view) (if used (bytes-text (* 1024 used)) "—")
                   (if memory (format nil "~A total" (bytes-text (* 1024 memory))) "Physical memory")
                   (when (and used (plusp memory)) (/ (float used 1d0) memory)))
    (update-rates (activity-view-network view) (activity-sample-network sample) "Receive" "Send")
    (update-rates (activity-view-disk view) (activity-sample-disk sample) "Read" "Write")
    (setf (process-table-rows table) (activity-sample-processes sample)
          (process-table-total-memory table) memory)
    (refresh-process-table table)))

(defun request-activity-sample (view)
  ;; GTK calls this on its thread, and each view owns an independent sampler.
  (unless (and (activity-view-worker view)
               (sb-thread:thread-alive-p (activity-view-worker view)))
    (setf (activity-view-worker view)
          (sb-thread:make-thread
           (lambda ()
             (handler-case
                 (let ((sample (sample-activity (activity-view-state view))))
                   (glib:idle-add (lambda ()
                                    (when (eq view *activity-view*)
                                      (handler-case (update-activity-view view sample)
                                        (error (condition) (report-tray-error condition))))
                                    nil)))
               (error (condition) (report-tray-error condition))))
           :name "nucleotide-tray sampling")))
  t)
