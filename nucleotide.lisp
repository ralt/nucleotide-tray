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
