;;;; Convenient entry point for exploring the Hyperdoc
;;
;;;; This file is in the public domain.

(defpackage #:hyperdoc-template/explorer
  (:use #:cl #:hyperdoc-template)
  (:export #:explore))

(in-package #:hyperdoc-template/explorer)

;;
;; Show the HyperDoc in the inspector
;;

(defun explore ()
  (clog-moldable-inspector:clog-inspect :object *hyperdoc* :pane-width "750px"))
