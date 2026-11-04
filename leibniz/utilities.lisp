;;;; Utilities for client code (not used by Leibniz)
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.utilities)

(defun leibniz-syntax (object)
  (with-output-to-string (s)
    (print-leibniz-syntax object s)))
