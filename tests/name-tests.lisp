;;;; Name tests
;;
;;;; Copyright (c) 2025 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package :leibniz.tests)

(def-suite names :in leibniz.tests:all-tests)

(in-suite names)

(test name-equality
  (is (eq (leibniz:name :noarg "x")
          (leibniz:name :noarg "x")))
  (is (eq (leibniz:name :prefix "x")
          (leibniz:name :prefix "x")))
  (is (eq (leibniz:name :infix "x")
          (leibniz:name :infix "x")))
  (is (eq (leibniz:name :var "x")
          (leibniz:name :var "x")))
  (is (eq (leibniz:name :bracket)
          (leibniz:name :bracket)))
  (is (eq (leibniz:name :subscript)
          (leibniz:name :subscript)))
  (is (eq (leibniz:name :superscript)
          (leibniz:name :superscript)))
  (is (not (equal (leibniz:name :noarg "x")
                  (leibniz:name :var "x"))))
  (is (not (equal (leibniz:name :noarg "x")
                  (leibniz:name :prefix "x"))))
  (is (not (equal (leibniz:name :noarg "x")
                  (leibniz:name :infix "x"))))
  (is (not (equal (leibniz:name :var "x")
                  (leibniz:name :prefix "x"))))
  (is (not (equal (leibniz:name :var "x")
                  (leibniz:name :infix "x"))))
  (is (not (equal (leibniz:name :prefix "x")
                  (leibniz:name :infix "x")))))
