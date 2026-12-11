(in-package #:nucleotide-tray)

(defvar *thread-lock* (sb-thread:make-mutex :name "nucleotide-tray startup"))
(defvar *thread* nil)
(defvar *ready-p* nil)
(defvar *show-on-start-p* nil)
(defvar *application* nil)

(defstruct dashboard
  window tray-row clock date memory load clock-source metrics-source)
(defvar *dashboard* nil)
(defparameter *dashboard-definition* (gensym "DASHBOARD"))
(defvar *open-dashboard-definition* nil)
(defvar *open-world-clocks* nil)

(defun null-pointer ()
  (sb-sys:int-sap 0))

(declaim (ftype function start-status-notifier stop-status-notifier
                populate-tray clear-tray-widgets report-tray-error
                make-activity-panel request-activity-sample))

(defvar *activity-view* nil)
(defvar *dashboard-css* nil)

(defun vertical-box (spacing)
  (gtk:make-box :orientation gtk:+orientation-vertical+ :spacing spacing))

(defun horizontal-box (spacing)
  (gtk:make-box :orientation gtk:+orientation-horizontal+ :spacing spacing))

(defun label (box text &optional class)
  (let ((label (gtk:make-label :str text)))
    (setf (gtk:label-xalign label) 0.0)
    (when class
      (gtk:widget-add-css-class label class))
    (gtk:box-append box label)
    label))

(defun apply-dashboard-style (window)
  (let ((display (gtk:widget-display window)))
    (unless *dashboard-css*
      (setf *dashboard-css* (gtk:make-css-provider)
            (gir:property (gtk:settings-get-for-display display) "gtk-application-prefer-dark-theme") t)
      (gtk:style-context-add-provider-for-display
       display *dashboard-css* gtk:+style-provider-priority-application+))
    (gtk:css-provider-load-from-path *dashboard-css*
                                     (namestring (asdf:system-relative-pathname
                                                  "nucleotide-tray" "dashboard.css")))
    (gtk:widget-add-css-class window "nucleotide-dashboard")))

(defun connect-dashboard-signal (widget signal handler)
  (gtk:connect widget signal
               (lambda (&rest arguments)
                 (handler-case (apply handler arguments)
                   (error (condition) (report-tray-error condition) nil)))))

(defun world-clock (panel title identifier)
  (let* ((zone (glib:make-identifier-time-zone :identifier identifier))
         (row (horizontal-box 8))
         (caption (label row title "quiet"))
         (value (label row "—" "world-time")))
    (setf (gtk:widget-hexpand-p caption) t)
    (gtk:box-append panel row)
    (when zone
      (lambda ()
        (let ((now (glib:make-now-date-time :tz zone)))
          (setf (gtk:label-text value) (glib:date-time-format now "%H:%M:%S")))))))

(defun make-time-panel ()
  (let* ((panel (vertical-box 10))
         (heading (label panel "Local time" "metric-title"))
         (clock (label panel "" "local-time"))
         (date (label panel "" "quiet"))
         (calendar (gtk:make-calendar)))
    (declare (ignore heading))
    (gtk:widget-add-css-class panel "card")
    (setf (gtk:widget-valign panel) gtk:+align-start+
          (gtk:widget-hexpand-p panel) nil
          (gtk:calendar-show-week-numbers-p calendar) t
          (gtk:widget-size-request panel) '(286 -1))
    (gtk:box-append panel calendar)
    (when *world-clocks*
      (label panel "World clocks" "section-title"))
    (values panel clock date
            (remove nil
                    (loop for (city identifier) in *world-clocks*
                          collect (world-clock panel city identifier))))))

(defun refresh-clock (dashboard clocks)
  (multiple-value-bind (clock date) (time-text)
    (unless (string= (gtk:label-text (dashboard-clock dashboard)) clock)
      (setf (gtk:label-text (dashboard-clock dashboard)) clock))
    (unless (string= (gtk:label-text (dashboard-date dashboard)) date)
      (setf (gtk:label-text (dashboard-date dashboard)) date)))
  (dolist (update clocks) (funcall update))
  t)

(defun close-dashboard (dashboard)
  (clear-tray-widgets)
  (glib:source-remove (dashboard-clock-source dashboard))
  (glib:source-remove (dashboard-metrics-source dashboard))
  (setf *activity-view* nil *dashboard* nil))

(defun start-activity-timer (dashboard activity)
  (request-activity-sample activity)
  ;; Rate counters need two samples. Take their baseline immediately and
  ;; wait only one second for the first measured rates.
  (glib:timeout-add-seconds
   1 (lambda ()
       (if (request-activity-sample activity)
           (progn
             (setf (dashboard-metrics-source dashboard)
                   (glib:timeout-add-seconds +sample-seconds+
                                             (lambda () (request-activity-sample activity) t)))
             nil)
           t))))

(defun build-dashboard ()
  (let* ((window (gtk:make-application-window :application *application*))
         (content (vertical-box 18))
         (header (horizontal-box 16))
         (title (vertical-box 6))
         (body (horizontal-box 16))
         (tray-row (horizontal-box 6)))
    (setf (gtk:window-title window) "Nucleotide Tray"
          (gtk:window-decorated-p window) nil
          (gtk:window-default-size window) '(1320 860)
          (gtk:widget-margin-all content) 22
          (gtk:widget-hexpand-p title) t
          (gtk:widget-vexpand-p body) t
          (gtk:widget-valign tray-row) gtk:+align-center+
          (gtk:window-child window) content)
    (apply-dashboard-style window)
    (gtk:widget-add-css-class tray-row "tray-row")
    (label title "System activity" "dashboard-title")
    (label title (format nil "Updates every ~D seconds" +sample-seconds+) "quiet")
    (gtk:box-append header title)
    (gtk:box-append header tray-row)
    (gtk:box-append content header)
    (gtk:box-append content body)
    (multiple-value-bind (panel activity) (make-activity-panel)
      (gtk:box-append body panel)
      (setf *activity-view* activity)
      (multiple-value-bind (sidebar clock date clocks) (make-time-panel)
        (gtk:box-append body sidebar)
        (let ((dashboard (make-dashboard :window window :tray-row tray-row :clock clock :date date)))
          (setf *dashboard* dashboard
                *open-dashboard-definition* *dashboard-definition*
                *open-world-clocks* (copy-tree *world-clocks*))
          (populate-tray)
          (refresh-clock dashboard clocks)
          (setf (dashboard-clock-source dashboard)
                (glib:timeout-add-seconds 1 (lambda () (refresh-clock dashboard clocks)))
                (dashboard-metrics-source dashboard)
                (start-activity-timer dashboard activity))
          (gtk:connect window "close-request"
                       (lambda (window)
                         (declare (ignore window))
                         (close-dashboard dashboard)
                         nil))
          dashboard)))))

(defun dashboard-needs-refresh-p ()
  (and *dashboard*
       (or (not (eq *dashboard-definition* *open-dashboard-definition*))
           (not (equal *world-clocks* *open-world-clocks*)))))

(defun present-dashboard ()
  (handler-case
      (progn
        (when (dashboard-needs-refresh-p)
          (gtk:window-close (dashboard-window *dashboard*)))
        (gtk:window-present (dashboard-window (or *dashboard* (build-dashboard)))))
    (error (condition) (report-tray-error condition)))
  nil)

(defun refresh-open-dashboard ()
  (when (dashboard-needs-refresh-p)
    (present-dashboard))
  nil)

(defun application-activated (app)
  (gio:application-hold app)
  (handler-case (start-status-notifier)
    (error (condition)
      (stop-status-notifier)
      (report-tray-error condition)))
  (let ((show (sb-thread:with-mutex (*thread-lock*)
                (setf *ready-p* t)
                (shiftf *show-on-start-p* nil))))
    (when show (present-dashboard))))

(defun run-gtk ()
  (handler-case
      ;; GTK's C code and worker threads expect the usual masked FP exceptions.
      (sb-int:with-float-traps-masked (:invalid :divide-by-zero :overflow)
        (setf *application*
              (gtk:make-application :application-id "com.github.ralt.NucleotideTray"
                                    :flags gio:+application-flags-non-unique+))
        (gtk:connect *application* "activate" #'application-activated)
        (unwind-protect (gtk:application-run *application* nil)
          (stop-status-notifier)
          (setf *application* nil)))
    (error (condition) (report-tray-error condition))))

(defun ensure-gtk (show)
  (sb-thread:with-mutex (*thread-lock*)
    (cond
      ((or (not *thread*) (not (sb-thread:thread-alive-p *thread*)))
       (setf *ready-p* nil
             *show-on-start-p* show
             *thread* (sb-thread:make-thread #'run-gtk :name "nucleotide-tray GTK")))
      (*ready-p*
       (glib:idle-add (if show #'present-dashboard #'refresh-open-dashboard)))
      (show
       (setf *show-on-start-p* t)))))

(defun start-tray ()
  "Start the session tray while leaving the dashboard closed."
  (ensure-gtk nil))

(defun open-dashboard ()
  "Present the dashboard inside the current SBCL process."
  (ensure-gtk t))
