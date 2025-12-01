;;;; HyperDoc definition
;;
;;;; Copyright (c) 2025 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz)

(hyperdoc:defhyperdoc *hyperdoc*
  ;; The id and title of the hyperdoc. You use either on to refer to it from
  ;; other Hyperdocs.
  :id "leibniz"
  :title "Leibniz: a Digital Scientific Notation"
  ;; The system name as defined in hyperdoc-template.asd
  :asdf-system-name "leibniz"
  ;; The subdirectory containing the hyperdoc. Must be defined as
  ;; a module in the system definition (hyperdoc-template.asd).
  :subdirectory "hyperdoc"
  ;; The title of the entry page of the Hyperdoc. This is the page
  ;; displayed when you open a Hyperdoc.
  :entry "Leibniz"
  ;; The list of tool identifiers (optional).
  :tools '()
  ;; The list of data objects (a list of (var-symbol . "Title") pairs)
  ;; (optional)
  :data '())
