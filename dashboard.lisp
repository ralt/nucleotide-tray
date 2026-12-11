(defpackage #:nucleotide-tray
  (:use #:cl #:sb-alien)
  (:export #:start-tray #:stop-tray #:*background-output* #:*world-clocks* #:*refresh-delay*))

(in-package #:nucleotide-tray)

(defvar *world-clocks*
  '(("UTC" "UTC")
    ("New York" "America/New_York")
    ("Los Angeles" "America/Los_Angeles")
    ("Kolkata" "Asia/Kolkata")
    ("Sydney" "Australia/Sydney"))
  "World clocks to show, as (LABEL IANA-TIME-ZONE) pairs. NIL hides the list.")

(defun read-memory (&optional (path #P"/proc/meminfo"))
  (with-open-file (stream path :if-does-not-exist nil)
    (when stream
      (loop with total and available
            for line = (read-line stream nil)
            while line
            for colon = (position #\: line)
            when colon
              do (let ((key (subseq line 0 colon)))
                   (cond
                     ((string= key "MemTotal")
                      (setf total (parse-integer line :start (1+ colon) :junk-allowed t)))
                     ((string= key "MemAvailable")
                      (setf available (parse-integer line :start (1+ colon) :junk-allowed t)))))
            when (and total (plusp total) available (<= 0 available total))
              return (values (- total available) total)))))

(defun time-text ()
  (multiple-value-bind (second minute hour day month year) (get-decoded-time)
    (values (format nil "~2,'0D:~2,'0D:~2,'0D" hour minute second)
            (format nil "~D-~2,'0D-~2,'0D" year month day))))
