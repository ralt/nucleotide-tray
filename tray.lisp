(in-package #:nucleotide-tray)

(defparameter *watcher-name* "org.kde.StatusNotifierWatcher")
(defparameter *watcher-path* "/StatusNotifierWatcher")
(defparameter *item-interface* "org.kde.StatusNotifierItem")
(defparameter *dbus-properties* "org.freedesktop.DBus.Properties")
(defparameter *dbus-menu* "com.canonical.dbusmenu")
(defparameter *dbus-daemon* "org.freedesktop.DBus")
(defparameter *watcher-xml*
  "<node><interface name='org.kde.StatusNotifierWatcher'>
   <method name='RegisterStatusNotifierItem'><arg type='s' direction='in'/></method>
   <method name='RegisterStatusNotifierHost'><arg type='s' direction='in'/></method>
   <property name='RegisteredStatusNotifierItems' type='as' access='read'/>
   <property name='IsStatusNotifierHostRegistered' type='b' access='read'/>
   <property name='ProtocolVersion' type='i' access='read'/>
   <signal name='StatusNotifierItemRegistered'><arg type='s'/></signal>
   <signal name='StatusNotifierItemUnregistered'><arg type='s'/></signal>
   <signal name='StatusNotifierHostRegistered'/>
   <signal name='StatusNotifierHostUnregistered'/>
   </interface></node>")

(defvar *watcher-owned-p* nil)
(defvar *watcher-request* nil)
(defvar *watcher-object* nil)
(defvar *subscriptions* nil)
(defvar *tray-items* (make-hash-table :test #'equal))

(defstruct tray-item
  owner path address
  properties refreshing-p refresh-again-p
  widget image popover)

(defun emit-watcher (signal &optional (parameters (null-pointer))
                            (interface *watcher-name*))
  (g-dbus-connection-emit-signal *session-bus* nil *watcher-path* interface signal
                                 parameters (null-pointer)))

(defvar *tray-view* nil)
(declaim (ftype function refresh-item))

(defun tray-view-changed (event item)
  (when *tray-view* (funcall *tray-view* event item)))

(defun registered-items-variant ()
  (string-array-variant
   (loop for item being the hash-values of *tray-items* collect (tray-item-address item))))

(defun emit-items-changed ()
  (emit-watcher
   "PropertiesChanged"
   (variant-tuple
    (g-variant-new-string *watcher-name*)
    (call-with-variant-array
     (list (g-variant-new-dict-entry
            (g-variant-new-string "RegisteredStatusNotifierItems")
            (g-variant-new-variant (registered-items-variant))))
     (lambda (data count) (g-variant-new-array (null-pointer) data count)))
    (string-array-variant nil))
   *dbus-properties*))

(defun item-key (owner path)
  (cons owner path))

(defun add-tray-item (owner path address)
  (let ((key (item-key owner path)))
    (unless (gethash key *tray-items*)
      (let ((item (make-tray-item :owner owner :path path :address address)))
        (setf (gethash key *tray-items*) item)
        (emit-items-changed)
        (emit-watcher "StatusNotifierItemRegistered"
                      (variant-tuple (g-variant-new-string address)))
        (tray-view-changed :add item)
        (refresh-item item)))))

(defun remove-tray-item (key)
  (let ((item (gethash key *tray-items*)))
    (when item
      (remhash key *tray-items*)
      (tray-view-changed :remove item)
      (with-variant (properties (or (tray-item-properties item) (null-pointer)))
        (setf (tray-item-properties item) nil))
      (when *watcher-owned-p*
        (emit-items-changed)
        (emit-watcher "StatusNotifierItemUnregistered"
                      (variant-tuple (g-variant-new-string (tray-item-address item))))))))

(defun tray-item-registered-p (item)
  (eq item (gethash (item-key (tray-item-owner item) (tray-item-path item)) *tray-items*)))

(defun complete-registration (invocation owner path address)
  (add-tray-item owner path address)
  (g-dbus-method-invocation-return-value invocation (null-pointer)))

(defun reject-registration (invocation message)
  (g-dbus-method-invocation-return-dbus-error
   invocation "org.freedesktop.DBus.Error.InvalidArgs" message))

(defun handle-item-registration (sender service invocation)
  (let* ((slash (position #\/ service))
         (name (if slash (subseq service 0 slash) service))
         (path (if slash (subseq service slash) "/StatusNotifierItem")))
    (cond
      ((or (zerop (g-variant-is-object-path path))
           (and (plusp (length name)) (zerop (g-dbus-is-name name))))
       (reject-registration invocation "Invalid StatusNotifierItem address"))
      ((or (and slash (zerop slash)) (string= name sender))
       (complete-registration invocation sender path (concatenate 'string sender path)))
      ((zerop (length name))
       (reject-registration invocation "Missing StatusNotifierItem bus name"))
      (t
       (dbus-call
        *dbus-daemon* "/org/freedesktop/DBus" *dbus-daemon* "GetNameOwner"
        (variant-tuple (g-variant-new-string name))
        (lambda (reply)
          (if (and (variant-type-p reply "(s)") (string= sender (child-string reply 0)))
              (complete-registration invocation sender path (concatenate 'string name path))
              (reject-registration invocation "Sender does not own the registered bus name"))))))))

(define-alien-callable watcher-method void
    ((connection system-area-pointer) (sender c-string) (path c-string)
     (interface c-string) (method c-string) (parameters system-area-pointer)
     (invocation system-area-pointer) (data system-area-pointer))
  (let ((ignored (list connection path interface data)))
    (declare (ignore ignored)))
  (handler-case
      (cond
        ((string= method "RegisterStatusNotifierItem")
         (handle-item-registration sender (child-string parameters 0) invocation))
        (t (g-dbus-method-invocation-return-value invocation (null-pointer))))
    (error (condition)
      (report-tray-error condition)
      (reject-registration invocation "Cannot register tray item"))))

(define-alien-callable watcher-property system-area-pointer
    ((connection system-area-pointer) (sender c-string) (path c-string)
     (interface c-string) (property c-string) (error-out system-area-pointer)
     (data system-area-pointer))
  (let ((ignored (list connection sender path interface error-out data)))
    (declare (ignore ignored)))
  (handler-case
      (cond ((string= property "RegisteredStatusNotifierItems") (registered-items-variant))
            ((string= property "IsStatusNotifierHostRegistered") (g-variant-new-boolean 1))
            (t (g-variant-new-int32 0)))
    (error (condition)
      (report-tray-error condition)
      (null-pointer))))

(define-alien-callable watcher-acquired void
    ((connection system-area-pointer) (name c-string) (data system-area-pointer))
  (let ((ignored (list connection name data))) (declare (ignore ignored)))
  (setf *watcher-owned-p* t)
  (emit-watcher "StatusNotifierHostRegistered" (variant-tuple)))

(define-alien-callable watcher-lost void
    ((connection system-area-pointer) (name c-string) (data system-area-pointer))
  (let ((ignored (list connection name data))) (declare (ignore ignored)))
  (setf *watcher-owned-p* nil)
  (dolist (key (loop for key being the hash-keys of *tray-items* collect key))
    (remove-tray-item key)))

(define-alien-callable tray-signal void
    ((connection system-area-pointer) (sender c-string) (path c-string)
     (interface c-string) (signal c-string) (parameters system-area-pointer)
     (data system-area-pointer))
  (let ((ignored (list connection interface data))) (declare (ignore ignored)))
  (handler-case
      (cond
        ((string= signal "NameOwnerChanged")
         (let ((name (child-string parameters 0))
               (old (child-string parameters 1))
               (new (child-string parameters 2)))
           (unless (string= old new)
             (dolist (key (loop for key being the hash-keys of *tray-items* using (hash-value item)
                               when (or (string= name (tray-item-owner item))
                                        (string= (tray-item-address item)
                                                 (concatenate 'string name (tray-item-path item))))
                                 collect key))
               (remove-tray-item key)))))
        (t
         (let ((item (gethash (item-key sender path) *tray-items*)))
           (when item (refresh-item item)))))
    (error (condition) (report-tray-error condition))))

(define-alien-type watcher-vtable
  (struct watcher-vtable
    (method system-area-pointer)
    (get-property system-area-pointer)
    (set-property system-area-pointer)
    (padding (array system-area-pointer 8))))

(defun start-status-notifier ()
  (load-shared-object "libgio-2.0.so.0")
  (load-shared-object "libglib-2.0.so.0")
  (load-shared-object "libgobject-2.0.so.0")
  (unless *session-bus*
    (let ((bus (g-bus-get-sync +session-bus+ (null-pointer) (null-pointer))))
      (when (pointer-null-p bus)
        (error "Cannot connect to the session bus"))
      (setf *session-bus* bus))
    (let ((node (g-dbus-node-info-new-for-xml *watcher-xml* (null-pointer))))
      (when (pointer-null-p node)
        (error "Invalid StatusNotifierWatcher interface"))
      (unwind-protect
           (with-alien ((vtable watcher-vtable))
             (setf (slot vtable 'method) (callback 'watcher-method)
                   (slot vtable 'get-property) (callback 'watcher-property)
                   (slot vtable 'set-property) (null-pointer))
             (dotimes (index 8)
               (setf (deref (slot vtable 'padding) index) (null-pointer)))
             (setf *watcher-object*
                   (g-dbus-connection-register-object
                    *session-bus* *watcher-path*
                    (g-dbus-node-info-lookup-interface node *watcher-name*)
                    (alien-sap (addr vtable)) (null-pointer) (null-pointer) (null-pointer)))
             (when (zerop *watcher-object*)
               (error "Cannot export StatusNotifierWatcher")))
        (g-dbus-node-info-unref node)))
    (flet ((subscribe (sender interface member arg0)
             (g-dbus-connection-signal-subscribe
              *session-bus* sender interface member nil arg0 0
              (callback 'tray-signal) (null-pointer) (null-pointer))))
      (setf *subscriptions*
            (list (subscribe *dbus-daemon* *dbus-daemon* "NameOwnerChanged" nil)
                  (subscribe nil *item-interface* nil nil)
                  (subscribe nil *dbus-properties* "PropertiesChanged" *item-interface*))))
    ;; Queue behind a running watcher so the old tray can be stopped after
    ;; Nucleotide has loaded the module.
    (setf *watcher-request*
          (g-bus-own-name-on-connection *session-bus* *watcher-name* 0
                                        (callback 'watcher-acquired) (callback 'watcher-lost)
                                        (null-pointer) (null-pointer)))))

(defun stop-status-notifier ()
  (when *session-bus*
    (when *watcher-request*
      (g-bus-unown-name *watcher-request*))
    (dolist (id *subscriptions*)
      (g-dbus-connection-signal-unsubscribe *session-bus* id))
    (when (and *watcher-object* (plusp *watcher-object*))
      (g-dbus-connection-unregister-object *session-bus* *watcher-object*))
    (setf *watcher-owned-p* nil)
    (dolist (key (loop for key being the hash-keys of *tray-items* collect key))
      (remove-tray-item key))
    (g-object-unref *session-bus*)
    (setf *session-bus* nil *watcher-request* nil *watcher-object* nil *subscriptions* nil)))
