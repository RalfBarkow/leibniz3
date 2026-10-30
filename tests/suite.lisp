;;;; Leibniz test suite
;;
;;;; Copyright (c) 2025 Konrad Hinsen <konrad.hinsen@fastmail.net>

(defpackage leibniz.tests
  (:use :cl :leibniz :fiveam)
  (:export :all-tests))

(in-package :leibniz.tests)

(def-suite all-tests)

(defun gen-term (sort &optional (max-depth 3))
  (lambda () (leibniz.random:random-term sort :max-depth max-depth)))
