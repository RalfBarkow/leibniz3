;;;; HyperDoc definition
;;
;;;; This file is in the public domain.

(in-package #:hyperdoc-template)

(defvar *hyperdoc*
  (hyperdoc/core:make-hyperdoc
   ;; The title of the hyperdoc. You use this title to refer to it from
   ;; other Hyperdocs.
   :title "A HyperDoc template"
   ;; The system name as defined in hyperdoc-template.asd
   :asdf-system-name "hyperdoc-template"
   ;; The subdirectory containing the hyperdoc. Must be defined as
   ;; a module in the system definition (hyperdoc-template.asd).
   :subdirectory "hyperdoc"
   ;; The title of the entry page of the Hyperdoc. This is the page
   ;; displayed when you open a Hyperdoc.
   :entry "A HyperDoc template"))

(hyperdoc/core:register *hyperdoc*)
