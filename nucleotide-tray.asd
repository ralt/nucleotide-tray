(asdf:defsystem "nucleotide-tray"
  :description "An in-process Common Lisp Wayland dashboard and system tray for Nucleotide"
  :license "GPL-3.0-or-later"
  :depends-on ("sb-posix" "wayflan-client" "cl-cairo2" "cl-glib")
  :defsystem-depends-on ("sb-rotate-byte" "wayflan-client")
  :serial t
  :components ((:file "dashboard")
               (:file "processes")
               (:file "dbus")
               (:file "tray")
               (:file "tray-actions")
               (:file "indicators")
               (:file "native-package")
               (:module "protocol"
                :components ((:wayflan-client-impl "wlr-layer-shell-unstable-v1"
                              :in-package "nucleotide-tray.layer-shell")
                             (:wayflan-client-impl "cursor-shape-v1"
                              :in-package "nucleotide-tray.cursor-shape")))
               (:file "native-surface")
               (:file "native-render")))
