;;;; Declarations used in context definitions
;;
;;;; Copyright (c) 2025-2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.declarations)

(defstruct op-term
  (op nil :read-only t :type op-name)
  (args nil :read-only t :type list))

(defstruct var-term
  (name nil :read-only t :type var-name)
  (sort nil :read-only t :type (or null op-name)))

(defstruct literal-term
  (value nil :read-only t :type (or number string)))

(deftype term ()
  '(or op-term var-term literal-term))

(defstruct sort-declaration
  (name nil :read-only t :type op-name))

(defstruct subsort-declaration
  (subsort-name nil :read-only t :type op-name)
  (supersort-name nil :read-only t :type op-name))

(defstruct op-declaration
  (name nil :read-only t :type op-name)
  (arg-sort-names nil :read-only t :type list)
  (sort-names nil :read-only t :type list))

(defstruct rule-declaration
  (label nil :read-only t)
  (pattern nil :read-only t :type term)
  (condition nil :read-only t :type (or null term))
  (replacement nil :read-only t :type term))

(defstruct axiom-declaration
  (left-pattern nil :read-only t :type term)
  (right-pattern nil :read-only t :type term)
  (condition nil :read-only t :type (or null term)))
