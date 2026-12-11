(in-package #:nucleotide-tray)

(defun null-pointer () (sb-sys:int-sap 0))

(defconstant +session-bus+ 2)
(defconstant +dbus-timeout-ms+ 1500)

(defmacro foreign-pointer-routine (name return-type &rest arguments)
  `(define-alien-routine ,name ,return-type
     ,@(mapcar (lambda (argument)
                 (if (consp argument) argument (list argument 'system-area-pointer)))
               arguments)))

(foreign-pointer-routine g-object-unref void object)
(foreign-pointer-routine g-bus-get-sync system-area-pointer (kind int) cancellable error)
(foreign-pointer-routine g-dbus-node-info-new-for-xml system-area-pointer (xml c-string) error)
(foreign-pointer-routine g-dbus-node-info-lookup-interface system-area-pointer node (name c-string))
(foreign-pointer-routine g-dbus-node-info-unref void node)
(foreign-pointer-routine g-dbus-connection-register-object unsigned-int
  connection (path c-string) info vtable data destroy error)
(foreign-pointer-routine g-dbus-connection-unregister-object int connection (id unsigned-int))
(foreign-pointer-routine g-bus-own-name-on-connection unsigned-int
  connection (name c-string) (flags unsigned-int) acquired lost data destroy)
(foreign-pointer-routine g-bus-unown-name void (id unsigned-int))
(foreign-pointer-routine g-dbus-is-name int (name c-string))
(foreign-pointer-routine g-variant-is-object-path int (path c-string))
(foreign-pointer-routine g-dbus-connection-signal-subscribe unsigned-int
  connection (sender c-string) (interface c-string) (member c-string)
  (path c-string) (arg0 c-string) (flags unsigned-int) callback data destroy)
(foreign-pointer-routine g-dbus-connection-signal-unsubscribe void connection (id unsigned-int))
(foreign-pointer-routine g-dbus-connection-emit-signal int
  connection (destination c-string) (path c-string) (interface c-string)
  (signal c-string) parameters error)
(foreign-pointer-routine g-dbus-method-invocation-return-value void invocation value)
(foreign-pointer-routine g-dbus-method-invocation-return-dbus-error void
  invocation (name c-string) (message c-string))
(foreign-pointer-routine g-dbus-connection-call void
  connection (destination c-string) (path c-string) (interface c-string)
  (method c-string) parameters reply-type (flags unsigned-int) (timeout int)
  cancellable callback data)
(foreign-pointer-routine g-dbus-connection-call-finish system-area-pointer connection result error)
(foreign-pointer-routine g-dbus-error-quark unsigned-int)
(foreign-pointer-routine g-error-matches int error (domain unsigned-int) (code int))
(foreign-pointer-routine g-error-free void error)
(foreign-pointer-routine g-variant-type-new system-area-pointer (type c-string))
(foreign-pointer-routine g-variant-type-free void type)
(foreign-pointer-routine g-variant-get-child-value system-area-pointer value (index unsigned-long))
(foreign-pointer-routine g-variant-lookup-value system-area-pointer dictionary (key c-string) type)
(foreign-pointer-routine g-variant-get-type-string c-string value)
(foreign-pointer-routine g-variant-get-string c-string value length)
(foreign-pointer-routine g-variant-get-boolean int value)
(foreign-pointer-routine g-variant-get-int32 int value)
(foreign-pointer-routine g-variant-n-children unsigned-long value)
(foreign-pointer-routine g-variant-get-variant system-area-pointer value)
(foreign-pointer-routine g-variant-unref void value)
(foreign-pointer-routine g-variant-new-tuple system-area-pointer children (count unsigned-long))
(foreign-pointer-routine g-variant-new-array system-area-pointer type children (count unsigned-long))
(foreign-pointer-routine g-variant-new-string system-area-pointer (value c-string))
(foreign-pointer-routine g-variant-new-int32 system-area-pointer (value int))
(foreign-pointer-routine g-variant-new-uint32 system-area-pointer (value unsigned-int))
(foreign-pointer-routine g-variant-new-boolean system-area-pointer (value int))
(foreign-pointer-routine g-variant-new-variant system-area-pointer value)
(foreign-pointer-routine g-variant-new-dict-entry system-area-pointer key value)

(defun pointer-null-p (pointer)
  (zerop (sb-sys:sap-int pointer)))

(defun callback (name)
  (alien-sap (alien-callable-function name)))

(defmacro with-variant ((name value) &body body)
  `(let ((,name ,value))
     (unwind-protect (progn ,@body)
       (unless (pointer-null-p ,name)
         (g-variant-unref ,name)))))

(defun variant-type-p (value type)
  (and (not (pointer-null-p value))
       (string= (g-variant-get-type-string value) type)))

(defun variant-string (value)
  (when (or (variant-type-p value "s") (variant-type-p value "o"))
    (g-variant-get-string value (null-pointer))))

(defun child-string (value index)
  (with-variant (child (g-variant-get-child-value value index))
    (variant-string child)))

(defun property-string (properties key)
  (with-variant (value (g-variant-lookup-value properties key (null-pointer)))
    (let ((text (variant-string value)))
      (when (and text (plusp (length text))) text))))

(defun property-boolean (properties key default)
  (with-variant (value (g-variant-lookup-value properties key (null-pointer)))
    (if (variant-type-p value "b") (not (zerop (g-variant-get-boolean value))) default)))

(defun call-with-variant-array (values function)
  (if values
      (let ((data (make-alien system-area-pointer (length values))))
        (unwind-protect
             (progn
               (loop for value in values for index from 0
                     do (setf (deref data index) value))
               (funcall function (alien-sap data) (length values)))
          (free-alien data)))
      (funcall function (null-pointer) 0)))

(defun variant-tuple (&rest values)
  (call-with-variant-array values #'g-variant-new-tuple))

(defun string-array-variant (strings)
  (let ((type (g-variant-type-new "s")))
    (unwind-protect
         (call-with-variant-array
          (mapcar #'g-variant-new-string strings)
          (lambda (data count) (g-variant-new-array type data count)))
      (g-variant-type-free type))))

(defvar *session-bus* nil)
(defvar *call-count* 0)
(defvar *pending-calls* (make-hash-table))

(defun report-tray-error (condition)
  (format *error-output* "~&nucleotide-tray: ~A~%" condition))

(defun dbus-unknown-method-p (failure)
  ;; G_DBUS_ERROR_UNKNOWN_METHOD
  (not (zerop (g-error-matches failure (g-dbus-error-quark) 19))))

(define-alien-callable dbus-reply void
    ((connection system-area-pointer) (result system-area-pointer) (data system-area-pointer))
  (let* ((id (sb-sys:sap-int data))
         (handler (gethash id *pending-calls*)))
    (remhash id *pending-calls*)
    (handler-case
        (if (consp handler)
            (with-alien ((failure system-area-pointer (null-pointer)))
              (unwind-protect
                   (with-variant (reply (g-dbus-connection-call-finish connection result
                                                                       (alien-sap (addr failure))))
                     (if (pointer-null-p failure)
                         (when (car handler) (funcall (car handler) reply))
                         (funcall (cdr handler) failure)))
                (unless (pointer-null-p failure) (g-error-free failure))))
            (with-variant (reply (g-dbus-connection-call-finish connection result (null-pointer)))
              (when handler (funcall handler reply))))
      (error (condition) (report-tray-error condition)))))

(defun dbus-call (destination path interface method parameters &optional function on-error)
  (if (or function on-error)
      (let ((id (incf *call-count*)))
        (setf (gethash id *pending-calls*) (if on-error (cons function on-error) function))
        (g-dbus-connection-call *session-bus* destination path interface method parameters
                                (null-pointer) 0 +dbus-timeout-ms+ (null-pointer)
                                (callback 'dbus-reply) (sb-sys:int-sap id)))
      (g-dbus-connection-call *session-bus* destination path interface method parameters
                              (null-pointer) 0 +dbus-timeout-ms+ (null-pointer)
                              (null-pointer) (null-pointer))))
