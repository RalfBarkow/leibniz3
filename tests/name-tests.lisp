;;;; Name tests
;;
;;;; Copyright (c) 2025-2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(defpackage leibniz.names.tests
  (:use #:cl
        #:leibniz.infrastructure
        #:leibniz.names
        #:fiveam)
  (:shadowing-import-from #:fiveam #:!))

(in-package :leibniz.names.tests)

(def-suite names :in leibniz.tests:all-tests)

(in-suite names)

(test name-equality
  (is (eq (name :noarg "x")
          (name :noarg "x")))
  (is (equal (name :noarg "x")
             (name :noarg "x")))
  (is (equalp (name :noarg "x")
              (name :noarg "x")))
  (is (equal? (name :noarg "x")
              (name :noarg "x")))
  (is (eq (name :prefix "x")
          (name :prefix "x")))
  (is (eq (name :infix "x")
          (name :infix "x")))
  (is (eq (name :var "x")
          (name :var "x")))
  (is (eq (name :bracket)
          (name :bracket)))
  (is (eq (name :subscript)
          (name :subscript)))
  (is (eq (name :superscript)
          (name :superscript)))
  (is (not (equal? (name :noarg "x")
                   (name :var "x"))))
  (is (not (equal? (name :noarg "x")
                   (name :prefix "x"))))
  (is (not (equal? (name :noarg "x")
                   (name :infix "x"))))
  (is (not (equal? (name :var "x")
                   (name :prefix "x"))))
  (is (not (equal? (name :var "x")
                   (name :infix "x"))))
  (is (not (equal? (name :prefix "x")
                   (name :infix "x")))))
