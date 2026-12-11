(in-package #:nucleotide-tray)

(defparameter +package-updater-id+ "org.guido-berhoerster.code.package-update-indicator")

(foreign-pointer-routine g-settings-schema-source-get-default system-area-pointer)
(foreign-pointer-routine g-settings-schema-source-lookup system-area-pointer
  source (schema-id c-string) (recursive int))
(foreign-pointer-routine g-settings-schema-unref void schema)
(foreign-pointer-routine g-settings-schema-has-key int schema (key c-string))
(foreign-pointer-routine g-settings-new-full system-area-pointer schema backend path)
(foreign-pointer-routine g-settings-get-value system-area-pointer settings (key c-string))
(foreign-pointer-routine g-spawn-command-line-async int (command c-string) error)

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

(defun item-call (item method &optional callback on-error)
  ;; Wayland does not expose global pointer coordinates to tray clients.
  (dbus-call (tray-item-owner item) (tray-item-path item) *item-interface* method
             (variant-tuple (g-variant-new-int32 0) (g-variant-new-int32 0)) callback on-error))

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

(defun launch-package-updater ()
  (let ((source (g-settings-schema-source-get-default))
        (key "update-command"))
    (unless (pointer-null-p source)
      (let ((schema (g-settings-schema-source-lookup source +package-updater-id+ 1)))
        (unless (pointer-null-p schema)
          (unwind-protect
               (when (plusp (g-settings-schema-has-key schema key))
                 (let ((settings (g-settings-new-full schema (null-pointer) (null-pointer))))
                   (unwind-protect
                        (with-variant (value (g-settings-get-value settings key))
                          (let ((command (variant-string value)))
                            (and command
                                 (plusp (g-spawn-command-line-async command (null-pointer))))))
                     (g-object-unref settings))))
            (g-settings-schema-unref schema)))))))

(defun activate-tray-item (item show-menu)
  (let* ((properties (tray-item-properties item))
         (updater (and properties (equal (property-string properties "Id") +package-updater-id+))))
    (if (and properties (not updater) (property-boolean properties "ItemIsMenu" nil))
        (funcall show-menu item)
        (item-call item "Activate" nil
                   (lambda (failure)
                     (when (tray-item-registered-p item)
                       (unless (and updater (dbus-unknown-method-p failure) (launch-package-updater))
                         (when (item-menu-path item) (funcall show-menu item)))))))))
