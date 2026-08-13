;;;; Parser tests
;;
;;;; Copyright (c) 2025 Konrad Hinsen <konrad.hinsen@fastmail.net>

(defpackage leibniz.parser.tests
  (:use #:cl
        #:esrap
        #:leibniz.names
        #:leibniz.declarations
        #:leibniz.parser
        #:fiveam)
  (:shadowing-import-from #:fiveam #:!)
  (:import-from #:arrow-macros
                #:-> #:-<> #:->> #:-<>> #:<> #:some-> #:some->>))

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
  (is (equalp (make-literal-term :value 0)
              (parse 'integer-number "0")))
  (is (equalp (make-literal-term :value 42)
              (parse 'integer-number "42")))
  (is (equalp (make-literal-term :value -1)
              (parse 'integer-number "-1")))
  (is (equalp (make-literal-term :value 0)
              (parse 'integer-number "-0"))))

(test parse-invalid-integers
  (signals esrap-parse-error
    (parse 'integer-number "abc"))
  (signals esrap-parse-error
    (parse 'integer-number "1.2"))
  (signals esrap-parse-error
    (parse 'integer-number "1e-2")))

(test parse-rationals
  (is (equalp (make-literal-term :value 1/3)
              (parse 'rational-number "1/3")))
  (is (equalp (make-literal-term :value -1/3)
              (parse 'rational-number "-1/3")))
  (is (equalp (make-literal-term :value 0)
              (parse 'rational-number "0/2")))
  (is (equalp (make-literal-term :value 21/17)
              (parse 'rational-number "21/17"))))

(test parse-invalid-rationals
  (signals esrap-parse-error
    ;; leading zero in denominator is not allowed
    (parse 'rational-number "1/02"))
  (signals esrap-parse-error
    ;; negative denominator is not allowed
    (parse 'rational-number "1/-2")))

(test parse-floats
  (is (equalp (make-literal-term :value 1.0d0)
              (parse 'fp-number "1.0")))
  (is (equalp (make-literal-term :value -2.0d0)
              (parse 'fp-number "-2.0")))
  (is (equalp (make-literal-term :value 1.5d0)
              (parse 'fp-number "1.5")))
  (is (equalp (make-literal-term :value 100.0d0)
              (parse 'fp-number "1e2")))
  (is (equalp (make-literal-term :value -150.0d0)
              (parse 'fp-number "-1.5e2")))
  (is (equalp (make-literal-term :value 0.5d0)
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
  (is (equalp (make-literal-term :value "abc")
              (parse 'string-literal (prin1-to-string "abc"))))
  (is (equalp (make-literal-term :value "")
              (parse 'string-literal (prin1-to-string ""))))
  (is (equalp (make-literal-term :value "x\"y")
              (parse 'string-literal (prin1-to-string "x\"y")))))

;;
;; Terms
;;

(test parse-terms
  (is (equalp (make-op-term :op (name :noarg "x") :args nil)
              (parse 'term "x")))
  (is (equalp (make-var-term :name (name :var "x"))
              (parse 'term "x_")))
  (is (equalp (make-op-term :op (name :prefix "f")
                            :args (list (make-op-term :op (name :noarg "x"))))
              (parse 'term "f(x)")))
  (is (equalp (let ((x (make-op-term :op (name :noarg "x")))
                    (y (make-op-term :op (name :noarg "y"))))
                (make-op-term :op (name :prefix "f")
                              :args (list x y)))
              (parse 'term "f(x, y)")))
  (is (equalp (let ((a (make-op-term :op (name :noarg "a")))
                    (b (make-op-term :op (name :noarg "b"))))
                (make-op-term :op (name :infix "+")
                              :args (list a b)))
              (parse 'term "a + b")))
  (is (equalp (let* ((x (make-op-term :op (name :noarg "x")))
                     (one (make-literal-term :value 1))
                     (two (make-literal-term :value 2))
                     (arg1 (make-op-term :op (name :bracket)
                                         :args (list x one)))
                     (arg2 (make-op-term :op (name :bracket)
                                         :args (list x two))))
                (make-op-term :op (name :infix "+")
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
  (is (equalp (make-sort-declaration :name (name :noarg "A"))
              (parse 'sort-declaration "A")))
  (is (equalp (make-subsort-declaration
               :subsort-name (name :noarg "A")
               :supersort-name (name :noarg "B"))
              (parse 'subsort-declaration "A ⊆ B")))
  (is (equalp (parse 'subsort-declaration "A⊆B")
              (parse 'subsort-declaration "A ⊆ B")))
  (loop for expr in '("Foo" "Bar" "ℤ")
        do (is (equal expr
                      (->> expr (parse 'sort-declaration) princ-to-string))))
  (loop for expr in '("Foo ⊆ Bar" "ℤ ⊆ ℚ" "ℕ ⊆ ℚ.nn")
        do (is (equal expr
                      (->> expr (parse 'subsort-declaration) princ-to-string)))))

(test parse-op-declarations
  (is (equalp (make-op-declaration
               :name (name :prefix "op")
               :arg-sort-names (list (name :noarg "A")
                                     (name :noarg "B"))
               :sort-names (list (name :noarg "X")
                                 (name :noarg "Y")))
              (parse 'op-declaration "op(A, B) : X, Y")))
  (is (equalp (make-op-declaration
               :name (name :infix "+")
               :arg-sort-names (list (name :noarg "A")
                                     (name :noarg "B"))
               :sort-names (list (name :noarg "X")
                                 (name :noarg "Y")))
              (parse 'op-declaration "A + B : X, Y")))
  (is (equalp (make-op-declaration
               :name (name :bracket)
               :arg-sort-names (list (name :noarg "A")
                                     (name :noarg "B"))
               :sort-names (list (name :noarg "X")
                                 (name :noarg "Y")))
              (parse 'op-declaration "A[B] : X, Y")))
  (is (equalp (make-op-declaration
               :name (name :subscript)
               :arg-sort-names (list (name :noarg "A")
                                     (name :noarg "B"))
               :sort-names (list (name :noarg "X")
                                 (name :noarg "Y")))
              (parse 'op-declaration "A\\(B) : X, Y")))
  (is (equalp (make-op-declaration
               :name (name :superscript)
               :arg-sort-names (list (name :noarg "A")
                                     (name :noarg "B"))
               :sort-names (list (name :noarg "X")
                                 (name :noarg "Y")))
              (parse 'op-declaration "A^(B) : X, Y")))
  (loop for expr in '("A : X" "op(A, B) : X, Y" "A + B : X"
                      "A\\(B) : X, Y" "A^(B) : X, Y" "A[B] : X, Y")
        do (is (equal expr
                      (->> expr (parse 'op-declaration) princ-to-string)))))

(test terms-in-declarations
  (loop for expr in '("a" "a + b" "a + b + c" "a + (b * c)" "(a + b) * c"
                      "a + (b + c)" "f(a, b)" "g[a]" "a^(b, c)" "a\\(b, c)"
                      "op(a) + op[b]" "(a, b, c)")
        do (is (equal expr
                      (->> expr (parse 'term) princ-to-string)))))

(test parse-rule-declarations
  (is (equalp (make-rule-declaration
               :label nil
               :pattern (parse 'term "x")
               :condition nil
               :replacement (parse 'term "y"))
              (parse 'rule-declaration "x ⇒ y")))
  (is (equalp (make-rule-declaration
               :label nil
               :pattern (parse 'term "x")
               :condition (parse 'term "c")
               :replacement (parse 'term "y"))
              (parse 'rule-declaration "x ⇒ y | c")))
  (is (equalp (make-rule-declaration
               :label '("foo" nil)
               :pattern (parse 'term "x")
               :condition nil
               :replacement (parse 'term "y"))
              (parse 'rule-declaration "foo: x ⇒ y")))
  (is (equalp (make-rule-declaration
               :label '("foo" 1)
               :pattern (parse 'term "x")
               :condition nil
               :replacement (parse 'term "y"))
              (parse 'rule-declaration "foo[1]: x ⇒ y")))
  (loop for expr in '("x ⇒ y" "x ⇒ y | c" "foo: x ⇒ y" "foo[1]: x ⇒ y"
                      "x_:s, x_ ⇒ y | x_ > 0")
        do (is (equal expr
                      (->> expr (parse 'rule-declaration) princ-to-string)))))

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
  (is (equalp (make-axiom-declaration
               :left-pattern (parse 'term "x")
               :right-pattern (parse 'term "y")
               :condition nil)
              (parse 'axiom-declaration "x = y")))
  (is (equalp (make-axiom-declaration
               :left-pattern (parse 'term "x")
               :right-pattern (parse 'term "y")
               :condition (parse 'term "c"))
              (parse 'axiom-declaration "x = y | c")))
  (loop for expr in '("x = y" "x = y | c" "x_:s, y_:t, x_ = y_")
        do (is (equal expr
                      (->> expr (parse 'axiom-declaration) princ-to-string)))))
