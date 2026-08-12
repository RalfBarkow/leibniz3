;;;; Declarations used in context definitions
;;
;;;; Copyright (c) 2025 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz)

(defstruct tst ;; term syntax tree
  (op nil :read-only t :type op-name)
  (args nil :read-only t :type list))

(defstruct var-spec
  (name nil :read-only t :type var-name)
  (sort nil :read-only t :type (or null op-name)))

(defstruct literal
  (value nil :read-only t :type (or number string)))

(deftype tdecl ()  ;; term in declaration
  '(or tst var-spec literal))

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
  (pattern nil :read-only t :type tdecl)
  (condition nil :read-only t :type (or null tdecl))
  (replacement nil :read-only t :type tdecl))

(defstruct axiom-declaration
  (left-pattern nil :read-only t :type tdecl)
  (right-pattern nil :read-only t :type tdecl)
  (condition nil :read-only t :type (or null tdecl)))
