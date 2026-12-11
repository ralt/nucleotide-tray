(defpackage #:nucleotide-tray
  (:use #:cl #:sb-alien)
  (:export #:open-dashboard #:start-tray))

(in-package #:nucleotide-tray)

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

(defun read-load (&optional (path #P"/proc/loadavg"))
  (with-open-file (stream path :if-does-not-exist nil)
    (when stream
      (let ((line (read-line stream nil)))
        (when line
          (subseq line 0 (position #\Space line)))))))

(defun memory-text ()
  (multiple-value-bind (used total) (read-memory)
    (if total
        (format nil "~,1F / ~,1F GiB" (/ used 1048576d0) (/ total 1048576d0))
        "Unavailable")))

(defun time-text ()
  (multiple-value-bind (second minute hour day month year) (get-decoded-time)
    (values (format nil "~2,'0D:~2,'0D:~2,'0D" hour minute second)
            (format nil "~D-~2,'0D-~2,'0D" year month day))))
