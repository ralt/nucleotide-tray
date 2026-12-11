(in-package #:nucleotide-tray)

(defconstant +icon-size+ 24)

(foreign-pointer-routine g-variant-get-fixed-array system-area-pointer
  value length (element-size unsigned-long))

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
               (render-item item))
             (when (shiftf (tray-item-refresh-again-p item) nil)
               (refresh-item item))))))))

(defun pixmap-score (width)
  (if (>= width +icon-size+) width (+ 512 (- width))))

(defun read-pixmap (pixmaps)
  (let ((chosen nil) (best most-positive-fixnum))
    (loop for index below (g-variant-n-children pixmaps)
          do (with-variant (pixmap (g-variant-get-child-value pixmaps index))
               (with-variant (width (g-variant-get-child-value pixmap 0))
                 (with-variant (height (g-variant-get-child-value pixmap 1))
                   (let ((w (g-variant-get-int32 width)) (h (g-variant-get-int32 height)))
                     (when (and (<= 1 w 512) (<= 1 h 512) (< (pixmap-score w) best))
                       (with-variant (pixels (g-variant-get-child-value pixmap 2))
                         (with-alien ((length unsigned-long))
                           (let ((data (g-variant-get-fixed-array pixels (alien-sap (addr length)) 1)))
                             (when (and (= length (* w h 4)) (not (pointer-null-p data)))
                               (setf best (pixmap-score w)
                                     chosen (list w h (loop for i below length
                                                            collect (sb-sys:sap-ref-8 data i))))))))))))))
    (when chosen
      (destructuring-bind (width height pixels) chosen
        (gdk:make-memory-texture :width width :height height :stride (* width 4)
                                 :format (gir:nget gdk:*ns* "MemoryFormat" :a8r8g8b8)
                                 :bytes (glib:make-bytes :data pixels))))))

(defun item-paintable (properties name)
  (with-variant (value (g-variant-lookup-value properties name (null-pointer)))
    (when (variant-type-p value "a(iiay)")
      (read-pixmap value))))

(defun item-tooltip (properties)
  (with-variant (tip (g-variant-lookup-value properties "ToolTip" (null-pointer)))
    (when (variant-type-p tip "(sa(iiay)ss)")
      (let ((title (child-string tip 2)) (body (child-string tip 3)))
        (cond
          ((and (plusp (length title)) (plusp (length body))) (format nil "~A~%~A" title body))
          ((plusp (length title)) title)
          ((plusp (length body)) body))))))

(defun render-item (item)
  (when (and (tray-item-widget item) (tray-item-properties item))
    (let* ((widget (tray-item-widget item))
           (image (tray-item-image item))
           (props (tray-item-properties item))
           (status (property-string props "Status"))
           (attention (equal status "NeedsAttention"))
           (name (or (and attention (property-string props "AttentionIconName"))
                     (property-string props "IconName")))
           (theme (gtk:icon-theme-get-for-display (gtk:widget-display image)))
           (theme-path (property-string props "IconThemePath")))
      (when (and theme-path (not (find theme-path (gtk:icon-theme-search-path theme) :test #'equal)))
        (gtk:icon-theme-add-search-path theme theme-path))
      (if (and name (gtk:icon-theme-has-icon theme name))
          (setf (gtk:image-from-icon-name image) name)
          (let ((pixmap (or (and attention (item-paintable props "AttentionIconPixmap"))
                            (item-paintable props "IconPixmap"))))
            (if pixmap
                (setf (gtk:image-from-paintable image) pixmap)
                (setf (gtk:image-from-icon-name image) (or name "image-missing")))))
      (setf (gtk:widget-tooltip-text widget) (or (item-tooltip props) (property-string props "Title"))
            (gtk:widget-visible-p widget) (not (equal status "Passive"))))))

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

(defun render-menu (node group item path &optional (depth 0))
  (let ((menu (gio:make-menu)) (section (gio:make-menu)))
    (labels ((append-section ()
               (unless (zerop (gio:menu-model-n-items section))
                 (gio:menu-append-section menu nil section)
                 (setf section (gio:make-menu))))
             (add-node (entry)
               (with-variant (properties (g-variant-get-child-value entry 1))
                 (when (property-boolean properties "visible" t)
                   (if (equal (property-string properties "type") "separator")
                       (append-section)
                       (let ((label (or (property-string properties "label") "")))
                         (with-variant (children (g-variant-get-child-value entry 2))
                           (if (and (< depth 12) (plusp (g-variant-n-children children)))
                               (gio:menu-append-submenu section label
                                                        (render-menu entry group item path (1+ depth)))
                               (with-variant (id-value (g-variant-get-child-value entry 0))
                                 (let* ((id (g-variant-get-int32 id-value))
                                        (action-name (format nil "item-~D" id))
                                        (action (gio:make-simple-action :name action-name :parameter-type nil)))
                                   (setf (gio:simple-action-enabled-p action)
                                         (property-boolean properties "enabled" t))
                                   (gtk:connect action "activate"
                                                (lambda (action parameter)
                                                  (declare (ignore action parameter))
                                                  (when (tray-item-registered-p item)
                                                    (menu-click item path id))))
                                   (gio:action-map-add-action group action)
                                   (with-variant (toggle (g-variant-lookup-value properties "toggle-state"
                                                                                (null-pointer)))
                                     (when (and (variant-type-p toggle "i")
                                                (= 1 (g-variant-get-int32 toggle)))
                                       (setf label (concatenate 'string "✓ " label))))
                                   (gio:menu-append section label (concatenate 'string "tray." action-name))))))))))))
      (with-variant (children (g-variant-get-child-value node 2))
        (dotimes (index (g-variant-n-children children))
          (with-variant (variant (g-variant-get-child-value children index))
            (with-variant (entry (g-variant-get-variant variant))
              (when (variant-type-p entry "(ia{sv}av)") (add-node entry))))))
      (append-section))
    menu))

(defun dismiss-item-menu (item)
  (when (tray-item-popover item)
    (gtk:popover-popdown (tray-item-popover item))
    (gtk:widget-unparent (tray-item-popover item))
    (setf (tray-item-popover item) nil)))

(defun show-menu-layout (item widget path reply)
  (when (and (eq widget (tray-item-widget item))
             (equal path (item-menu-path item))
             (variant-type-p reply "(u(ia{sv}av))"))
    (dismiss-item-menu item)
    (with-variant (root (g-variant-get-child-value reply 1))
      (let* ((group (gio:make-simple-action-group))
             (menu (render-menu root group item path))
             (popover (gtk:make-popover-menu :model menu)))
        (gtk:widget-insert-action-group popover "tray" group)
        (setf (gtk:widget-parent popover) widget
              (tray-item-popover item) popover)
        (gtk:popover-popup popover)))))

(defun show-item-menu (item)
  (let ((path (item-menu-path item))
        (widget (tray-item-widget item)))
    (when widget
      (if path
          (dbus-call
           (tray-item-owner item) path *dbus-menu* "AboutToShow"
           (variant-tuple (g-variant-new-int32 0))
           (lambda (unused)
             (declare (ignore unused))
             (when (eq widget (tray-item-widget item))
               (dbus-call (tray-item-owner item) path *dbus-menu* "GetLayout"
                          (variant-tuple (g-variant-new-int32 0) (g-variant-new-int32 -1)
                                         (string-array-variant nil))
                          (lambda (reply) (show-menu-layout item widget path reply))))))
          (item-call item "ContextMenu")))))

(defun activate-item (item)
  (if (and (tray-item-properties item)
           (property-boolean (tray-item-properties item) "ItemIsMenu" nil))
      (show-item-menu item)
      (item-call item "Activate"
                 (lambda (reply)
                   (when (and (pointer-null-p reply) (tray-item-registered-p item)
                              (item-menu-path item))
                     (show-item-menu item))))))

(defun add-item-widget (item)
  (when *dashboard*
    (let ((button (gtk:make-button))
          (image (gtk:make-image))
          (gesture (gtk:make-gesture-click)))
      (setf (gtk:button-child button) image
            (gtk:image-pixel-size image) +icon-size+
            (gtk:widget-visible-p button) nil
            (gtk:gesture-single-button gesture) 0
            (tray-item-widget item) button
            (tray-item-image item) image)
      (gtk:widget-add-css-class button "flat")
      (gtk:connect button "clicked" (lambda (widget) (declare (ignore widget)) (activate-item item)))
      (gtk:connect gesture "pressed"
                   (lambda (gesture count x y)
                     (declare (ignore count x y))
                     (case (gtk:gesture-single-current-button gesture)
                       (2 (item-call item "SecondaryActivate"))
                       (3 (show-item-menu item)))))
      (gtk:widget-add-controller button gesture)
      (gtk:box-append (dashboard-tray-row *dashboard*) button)
      (render-item item))))

(defun forget-item-widget (item remove)
  (when (tray-item-widget item)
    (dismiss-item-menu item)
    (when (and remove *dashboard*)
      (gtk:box-remove (dashboard-tray-row *dashboard*) (tray-item-widget item)))
    (setf (tray-item-widget item) nil
          (tray-item-image item) nil)))

(defun populate-tray ()
  (maphash (lambda (key item) (declare (ignore key)) (add-item-widget item)) *tray-items*))

(defun clear-tray-widgets ()
  (maphash (lambda (key item) (declare (ignore key)) (forget-item-widget item nil)) *tray-items*))
