;;;; Parsed declarations
;;
;;;; Copyright (c) 2025 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz)

(defstruct sort-declaration
  name)

(defstruct subsort-declaration
  subsort-name
  supersort-name)
