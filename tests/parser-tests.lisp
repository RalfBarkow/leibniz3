;;;; Parser tests
;;
;;;; Copyright (c) 2025 Konrad Hinsen <konrad.hinsen@fastmail.net>

(defpackage leibniz.parser.tests
  (:use #:cl #:esrap :leibniz.parser #:fiveam)
  (:shadowing-import-from #:fiveam #:!))

(in-package :leibniz.parser.tests)

(def-suite parser :in leibniz.tests:all-tests)

;;
;; Identifiers
;;

(def-suite parse-identifiers :in parser)
(in-suite parse-identifiers)

(test parse-op-identifiers
  (is (eq 'leibniz.identifiers::|an-identifier|
          (parse 'op-identifier "an-identifier")))
  (is (eq 'leibniz.identifiers::+
          (parse 'op-identifier "+")))
  (is (eq 'leibniz.identifiers::⊤
          (parse 'op-identifier "⊤")))
  (is (eq 'leibniz.identifiers::|𝔹|
          (parse 'op-identifier "𝔹")))
  (is (eq 'leibniz.identifiers::|ℕ⧺ℕ.nz⧺ℕ|
          (parse 'op-identifier "ℕ⧺ℕ.nz⧺ℕ"))))

(test parse-var-identifiers
  (is (eq 'leibniz.identifiers::|x_|
          (parse 'var-identifier "x_")))
  (is (eq 'leibniz.identifiers::|𝔹_|
          (parse 'var-identifier "𝔹_"))))

(test parse-invalid-identifiers
  (signals esrap-parse-error
    ;; colon not allowed
    (parse 'op-identifier "a:"))
  (signals esrap-parse-error
    ;; hat not allowed
    (parse 'op-identifier "^"))
  (signals esrap-parse-error
    ;; parse a var identifier as an op identifier
    (parse 'op-identifier "a_"))
  (signals esrap-parse-error
    ;; parse an op identifier as a var identifier
    (parse 'var-identifier "x")))

;;
;; Numbers
;;

(def-suite parse-numbers :in parser)
(in-suite parse-numbers)

(test parse-integers
  (is (equal 0 (parse 'integer-number "0")))
  (is (equal 42 (parse 'integer-number "42")))
  (is (equal -1 (parse 'integer-number "-1")))
  (is (equal 0 (parse 'integer-number "-0"))))

(test parse-invalid-integers
  (signals esrap-parse-error
    (parse 'integer-number "abc"))
  (signals esrap-parse-error
    (parse 'integer-number "1.2"))
  (signals esrap-parse-error
    (parse 'integer-number "1e-2")))

(test parse-rationals
  (is (equal 1/3 (parse 'rational-number "1/3")))
  (is (equal -1/3 (parse 'rational-number "-1/3")))
  (is (equal 0 (parse 'rational-number "0/2")))
  (is (equal 21/17 (parse 'rational-number "21/17"))))

(test parse-invalid-rationals
  (signals esrap-parse-error
    ;; leading zero in denominator is not allowed
    (parse 'rational-number "1/02"))
  (signals esrap-parse-error
    ;; negative denominator is not allowed
    (parse 'rational-number "1/-2")))

(test parse-floats
  (is (equal 1.0d0 (parse 'fp-number "1.0")))
  (is (equal -2.0d0 (parse 'fp-number "-2.0")))
  (is (equal 1.5d0 (parse 'fp-number "1.5")))
  (is (equal 100.0d0 (parse 'fp-number "1e2")))
  (is (equal -150.0d0 (parse 'fp-number "-1.5e2")))
  (is (equal 0.5d0 (parse 'fp-number "5e-1"))))

(test parse-invalid-floats
  (signals esrap-parse-error
    ;; Has neither fractional part nor exponent
    (parse 'fp-number "1"))
  (signals esrap-parse-error
    ;; Has d as an exponent marker
    (parse 'fp-number "1d0")))

;;
;; Strings
;;

(test parse-strings
  (is (equal "abc" (parse 'string (prin1-to-string "abc"))))
  (is (equal "" (parse 'string (prin1-to-string ""))))
  (is (equal "x\"y" (parse 'string (prin1-to-string "x\"y")))))
