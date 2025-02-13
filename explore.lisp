;;;; Convenient entry point for exploring the Hyperdoc
;;
;;;; This file is in the public domain.

(defpackage #:hyperdoc-template/explore
  (:use #:cl #:hyperdoc-template)
  (:export #:explore))

(in-package #:hyperdoc-template/explore)

;;
;; Show the HyperDoc in the inspector
;;

(defun explore ()
  (clog-moldable-inspector:clog-inspect :object *hyperdoc* :pane-width "750px"))
