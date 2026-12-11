(in-package #:nucleotide-tray)

(defvar *thread-lock* (sb-thread:make-mutex :name "nucleotide-tray startup"))
(defvar *thread* nil)
(defvar *ready-p* nil)
(defvar *show-on-start-p* nil)
(defvar *application* nil)

(defstruct dashboard
  window tray-row clock date memory load clock-source metrics-source)
(defvar *dashboard* nil)

(defun null-pointer ()
  (sb-sys:int-sap 0))

(declaim (ftype function start-status-notifier stop-status-notifier
                populate-tray clear-tray-widgets report-tray-error))

(defun vertical-box (spacing)
  (gtk:make-box :orientation gtk:+orientation-vertical+ :spacing spacing))

(defun label (box text &optional class)
  (let ((label (gtk:make-label :str text)))
    (setf (gtk:label-xalign label) 0.0)
    (when class
      (gtk:widget-add-css-class label class))
    (gtk:box-append box label)
    label))

(defun metric-label (box heading)
  (let ((section (vertical-box 4)))
    (label section heading "dim-label")
    (gtk:box-append box section)
    (label section "" "title-3")))

(defun refresh-clock (dashboard)
  (multiple-value-bind (clock date) (time-text)
    (setf (gtk:label-text (dashboard-clock dashboard)) clock
          (gtk:label-text (dashboard-date dashboard)) date))
  t)

(defun refresh-metrics (dashboard)
  (setf (gtk:label-text (dashboard-memory dashboard))
        (handler-case (memory-text) (file-error () "Unavailable"))
        (gtk:label-text (dashboard-load dashboard))
        (or (handler-case (read-load) (file-error () nil)) "Unavailable"))
  t)

(defun close-dashboard (dashboard)
  (clear-tray-widgets)
  (glib:source-remove (dashboard-clock-source dashboard))
  (glib:source-remove (dashboard-metrics-source dashboard))
  (setf *dashboard* nil))

(defun build-dashboard ()
  (let* ((window (gtk:make-application-window :application *application*))
         (content (vertical-box 18))
         (time (vertical-box 4))
         (tray-row (gtk:make-box :orientation gtk:+orientation-horizontal+ :spacing 8)))
    (setf (gtk:window-title window) "Nucleotide Tray"
          (gtk:window-default-size window) '(440 320)
          (gtk:widget-margin-all content) 24
          (gtk:window-child window) content)
    (label content "System status" "title-2")
    (gtk:box-append content tray-row)
    (gtk:box-append content time)
    (let ((dashboard (make-dashboard
                      :window window :tray-row tray-row
                      :clock (label time "" "title-1")
                      :date (label time "" "dim-label")
                      :memory (metric-label content "Memory used")
                      :load (metric-label content "Load average · 1 minute"))))
      (setq *dashboard* dashboard)
      (populate-tray)
      (refresh-clock dashboard)
      (refresh-metrics dashboard)
      (setf (dashboard-clock-source dashboard)
            (glib:timeout-add-seconds 1 (lambda () (refresh-clock dashboard)))
            (dashboard-metrics-source dashboard)
            (glib:timeout-add-seconds 10 (lambda () (refresh-metrics dashboard))))
      (gtk:connect window "close-request"
                   (lambda (window)
                     (declare (ignore window))
                     (close-dashboard dashboard)
                     nil))
      dashboard)))

(defun present-dashboard ()
  (handler-case
      (gtk:window-present (dashboard-window (or *dashboard* (build-dashboard))))
    (error (condition) (report-tray-error condition)))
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
      ((and show *ready-p*)
       (glib:idle-add #'present-dashboard))
      (show
       (setf *show-on-start-p* t)))))

(defun start-tray ()
  "Start the session tray while leaving the dashboard closed."
  (ensure-gtk nil))

(defun open-dashboard ()
  "Present the dashboard inside the current SBCL process."
  (ensure-gtk t))
