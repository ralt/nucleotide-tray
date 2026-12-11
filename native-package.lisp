(defpackage #:nucleotide-tray.layer-shell
  (:use #:cl #:wayflan-client #:wayflan-client.xdg-shell))

(in-package #:nucleotide-tray)

(defvar *background-output* nil
  "Wayland output name or model for the native dashboard. NIL selects the first output.")

(defstruct native-output name model scale)
(defstruct native-buffer proxy data bytes width height busy-p)
(defstruct native-menu-entry id text enabled children)
(defstruct native-tray
  context loop display registry compositor shm shell seat pointer keyboard
  (outputs (make-hash-table)) output surface layer frame
  width height (scale 1) buffers dirty-p paint-source clock-source sample-source
  (sampler (make-sample-state)) worker sample
  xkb-context keymap key-state
  (x 0d0) (y 0d0) (scroll 0) (sort :cpu) (query "") search-p
  rows table-key world-zones world-settings month year (menu-scroll 0) menu-stack menu-item menu-path hover (hit-areas nil))

(defvar *native-tray* nil)
(defvar *native-thread* nil)
(defvar *native-lock* (sb-thread:make-mutex :name "nucleotide-tray native"))

(sb-ext:add-package-local-nickname '#:wl '#:wayflan-client)
(sb-ext:add-package-local-nickname '#:layer '#:nucleotide-tray.layer-shell)
(sb-ext:add-package-local-nickname '#:draw '#:cl-cairo2)
