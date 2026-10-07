;;;; HyperDoc definition
;;
;;;; Copyright (c) 2025-2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.examples)

;;
;; Leibniz examples HyperDoc
;;

(defhyperdoc/leibniz *hyperdoc*
  ;; The title and id of the hyperdoc.
  :title "Leibniz examples"
  :id "leibniz-examples"
  ;; The system name as defined in hyperdoc-template.asd
  :asdf-system-name "leibniz/examples"
  ;; The subdirectory containing the hyperdoc. Must be defined as
  ;; a module in the system definition (hyperdoc-template.asd).
  :subdirectory "examples"
  ;; The id of the main page of the Hyperdoc. This is the page
  ;; displayed when you open a Hyperdoc.
  :main-page-id "Leibniz examples"
  ;; The list of tool identifiers (optional).
  :tools '()
  ;; The list of data objects (a list of (var-symbol . "Title") pairs)
  ;; (optional)
  :data '())
