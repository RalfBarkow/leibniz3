;;;; Declarations used in context definitions
;;
;;;; Copyright (c) 2025 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz)

(defstruct sort-declaration
  name)

(defstruct subsort-declaration
  subsort-name
  supersort-name)

(defstruct op-declaration
  name
  arg-sort-names
  sort-names)

(defstruct rule-declaration
  label
  pattern
  condition
  replacement)

(defstruct axiom-declaration
  left-pattern
  right-pattern
  condition)
