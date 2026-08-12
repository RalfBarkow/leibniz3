;;;; Parser tests
;;
;;;; Copyright (c) 2025 Konrad Hinsen <konrad.hinsen@fastmail.net>

(defpackage leibniz.parser.tests
  (:use #:cl #:esrap :leibniz.parser #:fiveam)
  (:import-from #:leibniz #:make-tst #:make-var-spec #:make-literal)
  (:shadowing-import-from #:fiveam #:!))

(in-package :leibniz.parser.tests)

(def-suite parser :in leibniz.tests:all-tests)

(in-suite parser)

;;
;; Identifiers
;;

(test parse-op-identifiers
  (is (equal "an-identifier"
             (parse 'op-identifier "an-identifier")))
  (is (equal "+"
             (parse 'op-identifier "+")))
  (is (equal "⊤"
             (parse 'op-identifier "⊤")))
  (is (equal "𝔹"
             (parse 'op-identifier "𝔹")))
  (is (equal "ℕ⧺ℕ.nz⧺ℕ"
             (parse 'op-identifier "ℕ⧺ℕ.nz⧺ℕ"))))

(test parse-var-identifiers
  (is (equal "x"
             (parse 'var-identifier "x_")))
  (is (equal "𝔹"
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

(test parse-integers
  (is (equalp (make-literal :value 0)
              (parse 'integer-number "0")))
  (is (equalp (make-literal :value 42)
              (parse 'integer-number "42")))
  (is (equalp (make-literal :value -1)
              (parse 'integer-number "-1")))
  (is (equalp (make-literal :value 0)
              (parse 'integer-number "-0"))))

(test parse-invalid-integers
  (signals esrap-parse-error
    (parse 'integer-number "abc"))
  (signals esrap-parse-error
    (parse 'integer-number "1.2"))
  (signals esrap-parse-error
    (parse 'integer-number "1e-2")))

(test parse-rationals
  (is (equalp (make-literal :value 1/3)
              (parse 'rational-number "1/3")))
  (is (equalp (make-literal :value -1/3)
              (parse 'rational-number "-1/3")))
  (is (equalp (make-literal :value 0)
              (parse 'rational-number "0/2")))
  (is (equalp (make-literal :value 21/17)
              (parse 'rational-number "21/17"))))

(test parse-invalid-rationals
  (signals esrap-parse-error
    ;; leading zero in denominator is not allowed
    (parse 'rational-number "1/02"))
  (signals esrap-parse-error
    ;; negative denominator is not allowed
    (parse 'rational-number "1/-2")))

(test parse-floats
  (is (equalp (make-literal :value 1.0d0)
              (parse 'fp-number "1.0")))
  (is (equalp (make-literal :value -2.0d0)
              (parse 'fp-number "-2.0")))
  (is (equalp (make-literal :value 1.5d0)
              (parse 'fp-number "1.5")))
  (is (equalp (make-literal :value 100.0d0)
              (parse 'fp-number "1e2")))
  (is (equalp (make-literal :value -150.0d0)
              (parse 'fp-number "-1.5e2")))
  (is (equalp (make-literal :value 0.5d0)
              (parse 'fp-number "5e-1"))))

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
  (is (equalp (make-literal :value "abc")
              (parse 'string-literal (prin1-to-string "abc"))))
  (is (equalp (make-literal :value "")
              (parse 'string-literal (prin1-to-string ""))))
  (is (equalp (make-literal :value "x\"y")
              (parse 'string-literal (prin1-to-string "x\"y")))))

;;
;; Terms
;;

(test parse-terms
  (is (equalp (make-tst :op (leibniz:name :noarg "x") :args nil)
              (parse 'term "x")))
  (is (equalp (make-var-spec :name (leibniz:name :var "x"))
              (parse 'term "x_")))
  (is (equalp (make-tst :op (leibniz:name :prefix "f")
                        :args (list (make-tst :op (leibniz:name :noarg "x"))))
              (parse 'term "f(x)")))
  (is (equalp (let ((x (make-tst :op (leibniz:name :noarg "x")))
                    (y (make-tst :op (leibniz:name :noarg "y"))))
                (make-tst :op (leibniz:name :prefix "f")
                          :args (list x y)))
              (parse 'term "f(x, y)")))
  (is (equalp (let ((a (make-tst :op (leibniz:name :noarg "a")))
                    (b (make-tst :op (leibniz:name :noarg "b"))))
                (make-tst :op (leibniz:name :infix "+")
                          :args (list a b)))
              (parse 'term "a + b")))
  (is (equalp (let* ((x (make-tst :op (leibniz:name :noarg "x")))
                     (one (make-literal :value 1))
                     (two (make-literal :value 2))
                     (arg1 (make-tst :op (leibniz:name :bracket)
                                     :args (list x one)))
                     (arg2 (make-tst :op (leibniz:name :bracket)
                                     :args (list x two))))
                (make-tst :op (leibniz:name :infix "+")
                          :args (list arg1 arg2)))
              (parse 'term "x[1] + x[2]")))
  (is (equalp (parse 'term "2 + 4 + 6 + 8")
              (parse 'term "((2 + 4) + 6) + 8"))))

(test parse-invalid-terms
  (signals esrap-parse-error
    ;; No chains of infix operators, unless all are the same,
    ;; because there are no precedence rules.
    (parse 'term "a + b * c")))

;;
;; Declarations
;;

(test parse-sort-declarations
  (is (equalp (leibniz:make-sort-declaration :name (leibniz:name :noarg "A"))
              (parse 'sort-declaration "A")))
  (is (equalp (leibniz:make-subsort-declaration
               :subsort-name (leibniz:name :noarg "A")
               :supersort-name (leibniz:name :noarg "B"))
              (parse 'subsort-declaration "A ⊆ B")))
  (is (equalp (parse 'subsort-declaration "A⊆B")
              (parse 'subsort-declaration "A ⊆ B"))))

(test parse-op-declarations
  (is (equalp (leibniz:make-op-declaration
               :name (leibniz:name :prefix "op")
               :arg-sort-names (list (leibniz:name :noarg "A")
                                     (leibniz:name :noarg "B"))
               :sort-names (list (leibniz:name :noarg "X")
                                 (leibniz:name :noarg "Y")))
              (parse 'op-declaration "op(A, B) : X, Y")))
  (is (equalp (leibniz:make-op-declaration
               :name (leibniz:name :infix "+")
               :arg-sort-names (list (leibniz:name :noarg "A")
                                     (leibniz:name :noarg "B"))
               :sort-names (list (leibniz:name :noarg "X")
                                 (leibniz:name :noarg "Y")))
              (parse 'op-declaration "A + B : X, Y")))
  (is (equalp (leibniz:make-op-declaration
               :name (leibniz:name :bracket)
               :arg-sort-names (list (leibniz:name :noarg "A")
                                     (leibniz:name :noarg "B"))
               :sort-names (list (leibniz:name :noarg "X")
                                 (leibniz:name :noarg "Y")))
              (parse 'op-declaration "A[B] : X, Y")))
  (is (equalp (leibniz:make-op-declaration
               :name (leibniz:name :subscript)
               :arg-sort-names (list (leibniz:name :noarg "A")
                                     (leibniz:name :noarg "B"))
               :sort-names (list (leibniz:name :noarg "X")
                                 (leibniz:name :noarg "Y")))
              (parse 'op-declaration "A\\(B) : X, Y")))
  (is (equalp (leibniz:make-op-declaration
               :name (leibniz:name :superscript)
               :arg-sort-names (list (leibniz:name :noarg "A")
                                     (leibniz:name :noarg "B"))
               :sort-names (list (leibniz:name :noarg "X")
                                 (leibniz:name :noarg "Y")))
              (parse 'op-declaration "A^(B) : X, Y"))))

(test parse-rule-declarations
  (is (equalp (leibniz:make-rule-declaration
               :label nil
               :pattern (parse 'term "x")
               :condition nil
               :replacement (parse 'term "y"))
              (parse 'rule-declaration "x ⇒ y")))
  (is (equalp (leibniz:make-rule-declaration
               :label nil
               :pattern (parse 'term "x")
               :condition (parse 'term "c")
               :replacement (parse 'term "y"))
              (parse 'rule-declaration "x ⇒ y | c")))
  (is (equalp (leibniz:make-rule-declaration
               :label '("foo" nil)
               :pattern (parse 'term "x")
               :condition nil
               :replacement (parse 'term "y"))
              (parse 'rule-declaration "foo: x ⇒ y")))
  (is (equalp (leibniz:make-rule-declaration
               :label '("foo" 1)
               :pattern (parse 'term "x")
               :condition nil
               :replacement (parse 'term "y"))
              (parse 'rule-declaration "foo[1]: x ⇒ y"))))

(test parse-invalid-rule-declarations
  (signals esrap-parse-error
    ;; No spaces between label and colon
    (parse 'rule-declaration "foo : x ⇒ y"))
  (signals esrap-parse-error
    ;; No spaces between label and index
    (parse 'rule-declaration "foo [1]: x ⇒ y"))
  (signals esrap-parse-error
    ;; No spaces around index
    (parse 'rule-declaration "foo[ 1 ]: x ⇒ y")))

(test parse-axiom-declarations
  (is (equalp (leibniz:make-axiom-declaration
               :left-pattern (parse 'term "x")
               :right-pattern (parse 'term "y")
               :condition nil)
              (parse 'axiom-declaration "x = y")))
  (is (equalp (leibniz:make-axiom-declaration
               :left-pattern (parse 'term "x")
               :right-pattern (parse 'term "y")
               :condition (parse 'term "c"))
              (parse 'axiom-declaration "x = y | c"))))
