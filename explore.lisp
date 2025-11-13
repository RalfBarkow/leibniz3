;;;; Convenient entry point for exploring the Hyperdoc
;;
;;;; Copyright (c) 2025 Konrad Hinsen <konrad.hinsen@fastmail.net>

(defpackage #:leibniz/explorer
  (:use #:cl #:leibniz)
  (:export #:explore))

(in-package #:leibniz/explorer)

;;
;; Show the HyperDoc in the inspector
;;

(defun explore ()
  (clog-moldable-inspector:clog-inspect :object *hyperdoc* :pane-width "750px"))
