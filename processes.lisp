(in-package #:nucleotide-tray)

(defvar *refresh-delay* 10
  "Seconds between activity samples, as a positive integer.")

(defstruct process-reading
  pid started command user state threads nice ticks rss cpu)
(defstruct system-reading
  cpu-clock memory available network disk sampled-at)
(defstruct sample-state
  previous-system (previous-processes (make-hash-table)) (users (make-hash-table)))
(defstruct activity-sample
  cpu memory available network disk processes)

(defun words (line)
  (uiop:split-string line :separator '(#\Space #\Tab)))

(defun numbers (line)
  (loop for word in (words line)
        unless (zerop (length word))
          collect (parse-integer word :junk-allowed t)))

(defun read-cpu-clock ()
  (with-open-file (stream #P"/proc/stat")
    (let ((counters (subseq (numbers (subseq (read-line stream) 4)) 0 8))
          (cores (loop for line = (read-line stream nil)
                       while (and line (> (length line) 3)
                                  (string= "cpu" line :end2 3)
                                  (digit-char-p (char line 3)))
                       count 1)))
      (list (reduce #'+ counters) (+ (fourth counters) (fifth counters)) (max cores 1)))))

(defun read-counter-pair (path reader)
  (with-open-file (stream path :if-does-not-exist nil)
    (when stream
      (loop with first = 0 and second = 0
            for line = (read-line stream nil)
            while line
            do (multiple-value-bind (a b) (funcall reader line)
                 (when a (incf first a))
                 (when b (incf second b)))
            finally (return (cons first second))))))

(defun read-network-counters ()
  (read-counter-pair #P"/proc/net/dev"
                     (lambda (line)
                       (let ((colon (position #\: line)))
                         (when (and colon (not (string= "lo" (string-trim " " (subseq line 0 colon)))))
                           (let ((fields (numbers (subseq line (1+ colon)))))
                             (values (first fields) (nth 8 fields))))))))

(defun physical-block-devices ()
  (loop for device in (directory #P"/sys/block/*" :resolve-symlinks nil)
        for target = (ignore-errors (truename device))
        when (and target (not (search "/virtual/" (namestring target))))
          collect (car (last (pathname-directory device)))))

(defun read-disk-counters ()
  (let ((devices (physical-block-devices)))
    (read-counter-pair #P"/proc/diskstats"
                       (lambda (line)
                         (let ((fields (remove "" (words line) :test #'equal)))
                           (when (member (third fields) devices :test #'equal)
                             (values (* 512 (parse-integer (nth 5 fields)))
                                     (* 512 (parse-integer (nth 9 fields))))))))))

(defun parse-process-stat (line)
  (let ((start (position #\( line))
        (end (position #\) line :from-end t)))
    (when (and start end (< start end))
      (let ((fields (remove "" (words (subseq line (1+ end))) :test #'equal)))
        (when (>= (length fields) 20)
          (make-process-reading
           :pid (parse-integer line :end start)
           :command (subseq line (1+ start) end)
           :state (first fields)
           :ticks (+ (parse-integer (nth 11 fields)) (parse-integer (nth 12 fields)))
           :nice (parse-integer (nth 16 fields))
           :threads (parse-integer (nth 17 fields))
           :started (parse-integer (nth 19 fields))))))))

(defun read-process-status (path)
  (with-open-file (stream path)
    (loop with uid and rss
          for line = (read-line stream nil)
          while line
          for colon = (position #\: line)
          when colon
            do (cond ((string= line "Uid" :end1 colon)
                      (setf uid (parse-integer line :start (1+ colon) :junk-allowed t)))
                     ((string= line "VmRSS" :end1 colon)
                      (setf rss (parse-integer line :start (1+ colon) :junk-allowed t))))
          when (and uid rss) return (values uid (* rss 1024))
          finally (return (values uid 0)))))

(defun read-process-command (path bytes)
  (handler-case
      (with-open-file (stream path :element-type '(unsigned-byte 8))
        (let* ((end (read-sequence bytes stream))
               (text (sb-ext:octets-to-string bytes :end end
                                            :external-format '(:utf-8 :replacement #\?)))
               (command (string-trim '(#\Space #\Tab #\Newline)
                                     (substitute-if #\Space
                                                    (lambda (character)
                                                      (member character '(#\Nul #\Newline #\Return)))
                                                    text))))
          (unless (zerop (length command)) command)))
    (file-error () nil)))

(defun user-name (uid users)
  (or (gethash uid users)
      (setf (gethash uid users)
            (or (ignore-errors (sb-posix:passwd-name (sb-posix:getpwuid uid)))
                (princ-to-string uid)))))

(defun read-process-stat (path)
  ;; A task name in /proc/PID/stat can contain parentheses and line breaks.
  (parse-process-stat (uiop:read-file-string path :external-format '(:utf-8 :replacement #\?))))

(defun read-process (directory users buffer)
  (handler-case
      (let* ((stat (merge-pathnames "stat" directory))
             (row (read-process-stat stat)))
        (when row
          (multiple-value-bind (uid rss) (read-process-status (merge-pathnames "status" directory))
            (when uid
              (setf (process-reading-user row) (user-name uid users)
                    (process-reading-rss row) rss
                    (process-reading-command row)
                    (or (read-process-command (merge-pathnames "cmdline" directory) buffer)
                        (process-reading-command row)))
              ;; A /proc entry can disappear or be recycled during the read.
              (let ((current (read-process-stat stat)))
                (when (and current (= (process-reading-started row) (process-reading-started current)))
                  row))))))
    (file-error () nil)
    (end-of-file () nil)
    (parse-error () nil)))

(defun counter-delta (previous current)
  (when (and previous current (<= previous current)) (- current previous)))

(defun sample-rates (old new elapsed)
  (when (and old new elapsed (plusp elapsed))
    (let ((a (counter-delta (car old) (car new)))
          (b (counter-delta (cdr old) (cdr new))))
      (when (and a b) (cons (/ a elapsed) (/ b elapsed))))))

(defun sample-system ()
  (multiple-value-bind (used total) (ignore-errors (read-memory))
    (make-system-reading
     :cpu-clock (ignore-errors (read-cpu-clock))
     :memory total :available (and total (- total used))
     :network (ignore-errors (read-network-counters))
     :disk (ignore-errors (read-disk-counters))
     :sampled-at (get-internal-real-time))))

(defun sample-activity (state)
  (let* ((now (sample-system))
         (previous (sample-state-previous-system state))
         (clock (system-reading-cpu-clock now))
         (old-clock (and previous (system-reading-cpu-clock previous)))
         (elapsed (and previous (/ (- (system-reading-sampled-at now)
                                      (system-reading-sampled-at previous))
                                   (float internal-time-units-per-second 1d0))))
         (ticks (counter-delta (first old-clock) (first clock)))
         (idle (counter-delta (second old-clock) (second clock)))
         (rows (make-hash-table))
         (buffer (make-array 8192 :element-type '(unsigned-byte 8)))
         (processes
           (loop for directory in (directory #P"/proc/*/" :resolve-symlinks nil)
                 for name = (car (last (pathname-directory directory)))
                 for process = (and (stringp name) (plusp (length name))
                                    (every #'digit-char-p name)
                                    (read-process directory (sample-state-users state) buffer))
                 when process
                   collect
                   (let* ((pid (process-reading-pid process))
                          (old (gethash pid (sample-state-previous-processes state))))
                     (when (and old ticks (plusp ticks)
                                (= (third clock) (third old-clock))
                                (= (process-reading-started old) (process-reading-started process)))
                       (let ((delta (counter-delta (process-reading-ticks old)
                                                   (process-reading-ticks process))))
                         (when delta
                           (setf (process-reading-cpu process) (/ (* 100d0 delta (third clock)) ticks)))))
                     (setf (gethash pid rows) process)))))
    (setf (sample-state-previous-system state) now
          (sample-state-previous-processes state) rows)
    (make-activity-sample
     :cpu (when (and ticks (plusp ticks) idle) (max 0d0 (- 100d0 (/ (* 100d0 idle) ticks))))
     :memory (system-reading-memory now) :available (system-reading-available now)
     :network (sample-rates (and previous (system-reading-network previous))
                            (system-reading-network now) elapsed)
     :disk (sample-rates (and previous (system-reading-disk previous))
                         (system-reading-disk now) elapsed)
     :processes processes)))
