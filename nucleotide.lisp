(in-package #:nucleotide.user)

(eval-when (:load-toplevel :execute)
  (let* ((directory (uiop:pathname-directory-pathname *load-truename*))
         ;; A session can provide its dependencies through its ASDF registry.
         ;; A local deployment may keep a private registry next to the module.
         (asdf:*central-registry*
           (append (uiop:subdirectories (merge-pathnames ".deps/" directory))
                   asdf:*central-registry*)))
    (asdf:load-asd (merge-pathnames "nucleotide-tray.asd" directory))
    (asdf:load-system "nucleotide-tray")))

;; Nucleotide rebuilds its command and binding registries on each config load.
(define-command open-nucleotide-tray (wm)
  "Show the Nucleotide system dashboard."
  (declare (ignore wm))
  (nucleotide-tray:open-dashboard))
