(in-package #:nucleotide-tray)

(defun refresh-item (item)
  (if (tray-item-refreshing-p item)
      (setf (tray-item-refresh-again-p item) t)
      (progn
        (setf (tray-item-refreshing-p item) t)
        (dbus-call
         (tray-item-owner item) (tray-item-path item) *dbus-properties* "GetAll"
         (variant-tuple (g-variant-new-string *item-interface*))
         (lambda (reply)
           (setf (tray-item-refreshing-p item) nil)
           (when (tray-item-registered-p item)
             (when (variant-type-p reply "(a{sv})")
               (let ((old (tray-item-properties item)))
                 (setf (tray-item-properties item) (g-variant-get-child-value reply 0))
                 (when old (g-variant-unref old)))
               (tray-view-changed :change item))
             (when (shiftf (tray-item-refresh-again-p item) nil)
               (refresh-item item))))))))

(defun item-call (item method &optional callback)
  ;; Wayland does not expose global pointer coordinates to tray clients.
  (dbus-call (tray-item-owner item) (tray-item-path item) *item-interface* method
             (variant-tuple (g-variant-new-int32 0) (g-variant-new-int32 0)) callback))

(defun item-menu-path (item)
  (let ((path (and (tray-item-properties item)
                   (property-string (tray-item-properties item) "Menu"))))
    (when (and path (not (string= path "/")) (plusp (g-variant-is-object-path path))) path)))

(defun menu-click (item path id)
  (dbus-call (tray-item-owner item) path *dbus-menu* "Event"
             (variant-tuple (g-variant-new-int32 id) (g-variant-new-string "clicked")
                            (g-variant-new-variant (g-variant-new-int32 0))
                            (g-variant-new-uint32 0))))

(defun request-item-menu (item path callback)
  (dbus-call
   (tray-item-owner item) path *dbus-menu* "AboutToShow"
   (variant-tuple (g-variant-new-int32 0))
   (lambda (unused)
     (declare (ignore unused))
     (when (and (tray-item-registered-p item) (equal path (item-menu-path item)))
       (dbus-call (tray-item-owner item) path *dbus-menu* "GetLayout"
                  (variant-tuple (g-variant-new-int32 0) (g-variant-new-int32 -1)
                                 (string-array-variant nil))
                  callback)))))

(defun activate-tray-item (item show-menu)
  (if (and (tray-item-properties item)
           (property-boolean (tray-item-properties item) "ItemIsMenu" nil))
      (funcall show-menu item)
      (item-call item "Activate"
                 (lambda (reply)
                   (when (and (pointer-null-p reply) (tray-item-registered-p item)
                              (item-menu-path item))
                     (funcall show-menu item))))))
