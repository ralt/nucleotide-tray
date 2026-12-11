(asdf:defsystem "nucleotide-tray"
  :description "An in-process Common Lisp dashboard and StatusNotifier host for Nucleotide"
  :license "GPL-3.0-or-later"
  :depends-on ("cl-gtk4" "cl-gdk4" "sb-posix")
  :serial t
  :components ((:file "dashboard")
               (:file "processes")
               (:file "gtk")
               (:file "activity-view")
               (:static-file "dashboard.css")
               (:file "dbus")
               (:file "tray")
               (:file "tray-widgets")))
