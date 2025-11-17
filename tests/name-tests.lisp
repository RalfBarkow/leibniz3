;;;; Name tests
;;
;;;; Copyright (c) 2025 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package :leibniz.tests)

(def-suite names :in leibniz.tests:all-tests)

(in-suite names)

(test name-equality
  (is (eq (leibniz:name :noarg "x")
          (leibniz:name :noarg "x")))
  (is (eq (leibniz:name :bracket)
          (leibniz:name :bracket)))
  (is (not (equal (leibniz:name :noarg "x")
                  (leibniz:name :prefix "x")))))
