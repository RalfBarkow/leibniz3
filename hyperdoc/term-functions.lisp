;;;; Functions on terms callable from Leibniz rules
;;
;;;; Copyright (c) 2025-2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.term-functions)

(defun term+ (signature a b)
  (when (and (is-literal? a)
             (is-literal? b))
    (make-literal-term signature
                       (+ (value-of a) (value-of b)))))
