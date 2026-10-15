;;;; Parser tests
;;
;;;; Copyright (c) 2025-2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package :leibniz.parser)

(eval-when (:compile-toplevel)
  (import '(fiveam:def-suite fiveam:in-suite
            fiveam:test fiveam:is fiveam:signals
            fiveam:for-all fiveam:gen-float)))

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
  (is (equal? (make-instance 'literal-term% :value 0)
              (parse 'integer-number "0")))
  (is (equal? (make-instance 'literal-term% :value 42)
              (parse 'integer-number "42")))
  (is (equal? (make-instance 'literal-term% :value -1)
              (parse 'integer-number "-1")))
  (is (equal? (make-instance 'literal-term% :value 0)
              (parse 'integer-number "-0"))))

(test parse-invalid-integers
  (signals esrap-parse-error
    (parse 'integer-number "abc"))
  (signals esrap-parse-error
    (parse 'integer-number "1.2"))
  (signals esrap-parse-error
    (parse 'integer-number "1e-2")))

(test parse-rationals
  (is (equal? (make-instance 'literal-term% :value 1/3)
              (parse 'rational-number "1/3")))
  (is (equal? (make-instance 'literal-term% :value -1/3)
              (parse 'rational-number "-1/3")))
  (is (equal? (make-instance 'literal-term% :value 0)
              (parse 'rational-number "0/2")))
  (is (equal? (make-instance 'literal-term% :value 21/17)
              (parse 'rational-number "21/17"))))

(test parse-invalid-rationals
  (signals esrap-parse-error
    ;; leading zero in denominator is not allowed
    (parse 'rational-number "1/02"))
  (signals esrap-parse-error
    ;; negative denominator is not allowed
    (parse 'rational-number "1/-2")))

(test parse-floats
  (is (equal? (make-instance 'literal-term% :value 1.0d0)
              (parse 'fp-literal "1.0")))
  (is (equal? (make-instance 'literal-term% :value -2.0d0)
              (parse 'fp-literal "-2.0")))
  (is (equal? (make-instance 'literal-term% :value 1.5d0)
              (parse 'fp-literal "1.5")))
  (is (equal? (make-instance 'literal-term% :value 100.0d0)
              (parse 'fp-literal "1e2")))
  (is (equal? (make-instance 'literal-term% :value -150.0d0)
              (parse 'fp-literal "-1.5e2")))
  (is (equal? (make-instance 'literal-term% :value 0.5d0)
              (parse 'fp-literal "5e-1")))
  (is (equal? (make-instance 'literal-term%
                             :value float-features:double-float-nan)
              (parse 'fp-literal "NaN")))
  (is (equal? (make-instance 'literal-term%
                             :value float-features:double-float-positive-infinity)
              (parse 'fp-literal "Inf")))
  (is (equal? (make-instance 'literal-term%
                             :value float-features:double-float-negative-infinity)
              (parse 'fp-literal "-Inf")))
  (is (equal? (parse 'fp-literal "Inf")
              (parse 'fp-literal "+Inf"))))

(test parse-invalid-floats
  (signals esrap-parse-error
    ;; Has neither fractional part nor exponent
    (parse 'fp-literal "1"))
  (signals esrap-parse-error
    ;; Has d as an exponent marker
    (parse 'fp-literal "1d0")))

(defun unparse-parse (x)
  (let* ((term (make-instance 'literal-term% :value x))
         (printed (with-output-to-string (s)
                    (leibniz.unparser:print-leibniz-syntax term s)))
         (parsed (parse 'fp-literal printed)))
    (value-of parsed)))

(test unparse-parse-floats
  (for-all ((x (gen-float :type 'double-float)))
    (is (> 1.0d-15 (/  (abs (- x (unparse-parse x))) (abs x))))))

;;
;; Strings
;;

(test parse-strings
  (is (equal? (make-instance 'literal-term% :value "abc")
              (parse 'string-literal (prin1-to-string "abc"))))
  (is (equal? (make-instance 'literal-term% :value "")
              (parse 'string-literal (prin1-to-string ""))))
  (is (equal? (make-instance 'literal-term% :value "x\"y")
              (parse 'string-literal (prin1-to-string "x\"y")))))

;;
;; Terms
;;

(test parse-terms
  (is (equal? (make-instance 'op-term% :op-name (name :noarg "x") :args nil)
              (parse 'term "x")))
  (is (equal? (make-instance 'var-term% :var-name (name :var "x"))
              (parse 'term "x_")))
  (is (equal? (make-instance 'op-term%
                             :op-name (name :prefix "f")
                             :args (list (make-instance 'op-term%
                                                        :op-name (name :noarg "x"))))
              (parse 'term "f(x)")))
  (is (equal? (let ((x (make-instance 'op-term% :op-name (name :noarg "x")))
                    (y (make-instance 'op-term% :op-name (name :noarg "y"))))
                (make-instance 'op-term%
                               :op-name (name :prefix "f")
                               :args (list x y)))
              (parse 'term "f(x, y)")))
  (is (equal? (let ((a (make-instance 'op-term% :op-name (name :noarg "a")))
                    (b (make-instance 'op-term% :op-name (name :noarg "b"))))
                (make-instance 'op-term%
                               :op-name (name :infix "+")
                               :args (list a b)))
              (parse 'term "a + b")))
  (is (equal? (let* ((x (make-instance 'op-term% :op-name (name :noarg "x")))
                     (one (make-instance 'literal-term% :value 1))
                     (two (make-instance 'literal-term% :value 2))
                     (arg1 (make-instance 'op-term%
                                          :op-name (name :bracket)
                                          :args (list x one)))
                     (arg2 (make-instance 'op-term%
                                          :op-name (name :bracket)
                                          :args (list x two))))
                (make-instance 'op-term%
                               :op-name (name :infix "+")
                               :args (list arg1 arg2)))
              (parse 'term "x[1] + x[2]")))
  (is (equal? (parse 'term "2 + 4 + 6 + 8")
              (parse 'term "((2 + 4) + 6) + 8"))))

(defun parse-unparse (text)
  (with-output-to-string (s)
    (leibniz.unparser:print-leibniz-syntax (parse 'term text) s)))

(test parse-unparse-terms
  (is (equal "a + b + c"
             (parse-unparse "a + b + c")))
  (is (equal "(a + b) - c"
             (parse-unparse "(a + b) - c")))
  (is (equal "a - (b + c)"
             (parse-unparse "a - (b + c)")))
  (is (equal "(a + b)[0]"
             (parse-unparse "(a + b)[0]")))
  (is (equal "(a + b)\\(0)"
             (parse-unparse "(a + b)\\(0)")))
  (is (equal "(a + b)^(0)"
             (parse-unparse "(a + b)^(0)"))))

(test parse-invalid-terms
  (signals esrap-parse-error
    ;; No chains of infix operators, unless all are the same,
    ;; because there are no precedence rules.
    (parse 'term "a + b * c")))

(test unparse-parse-terms
  (parse 'term "(a + b)[0]"))
;;
;; Declarations
;;

(test parse-sort-declarations
  (is (equal? (make-instance 'sort-declaration :name (name :sort "A"))
              (parse 'sort-declaration "A")))
  (is (equal? (parse 'sort-or-subsort-declaration "A")
              (parse 'sort-declaration "A")))
  (is (equal? (make-instance 'subsort-declaration
                             :subsort (name :sort "A")
                             :supersort (name :sort "B"))
              (parse 'subsort-declaration "A ⊆ B")))
  (is (equal? (parse 'subsort-declaration "A⊆B")
              (parse 'subsort-declaration "A ⊆ B")))
  (is (equal? (parse 'sort-or-subsort-declaration "A ⊆ B")
              (parse 'subsort-declaration "A ⊆ B")))
  (loop for expr in '("Foo" "Bar" "ℤ")
        do (is (equal expr
                      (->> expr (parse 'sort-declaration) princ-to-string))))
  (loop for expr in '("Foo ⊆ Bar" "ℤ ⊆ ℚ" "ℕ ⊆ ℚ.nn")
        do (is (equal expr
                      (->> expr (parse 'subsort-declaration) princ-to-string)))))

(test parse-op-declarations
  (is (equal? (make-instance 'op-declaration
                             :name (name :prefix "op")
                             :args (list (name :sort "A")
                                         (name :sort "B"))
                             :sorts (list (name :sort "X")
                                          (name :sort "Y")))
              (parse 'op-declaration "op(A, B) : X : Y")))
  (is (equal? (make-instance 'op-declaration
                             :name (name :infix "+")
                             :args (list (name :sort "A")
                                         (name :sort "B"))
                             :sorts (list (name :sort "X")
                                          (name :sort "Y")))
              (parse 'op-declaration "A + B : X : Y")))
  (is (equal? (make-instance 'op-declaration
                             :name (name :bracket)
                             :args (list (name :sort "A")
                                         (name :sort "B"))
                             :sorts (list (name :sort "X")
                                          (name :sort "Y")))
              (parse 'op-declaration "A[B] : X : Y")))
  (is (equal? (make-instance 'op-declaration
                             :name (name :subscript)
                             :args (list (name :sort "A")
                                         (name :sort "B"))
                             :sorts (list (name :sort "X")
                                          (name :sort "Y")))
              (parse 'op-declaration "A\\(B) : X : Y")))
  (is (equal? (make-instance 'op-declaration
                             :name (name :superscript)
                             :args (list (name :sort "A")
                                         (name :sort "B"))
                             :sorts (list (name :sort "X")
                                          (name :sort "Y")))
              (parse 'op-declaration "A^(B) : X : Y")))
  (loop for expr in '("A : X"
                      "op(A, B) : X : Y"
                      "A + B : X"
                      "A\\(B) : X : Y"
                      "A^(B) : X : Y"
                      "A[B] : X : Y")
        do (is (equal expr
                      (->> expr (parse 'op-declaration) princ-to-string)))))

(test terms-in-declarations
  (loop for expr in '("a" "a + b" "a + b + c" "a + (b * c)" "(a + b) * c"
                      "a + (b + c)" "f(a, b)" "g[a]" "a^(b, c)" "a\\(b, c)"
                      "op(a) + op[b]" "(a, b, c)")
        do (is (equal expr
                      (->> expr (parse 'term) princ-to-string)))))

(test parse-rule-declarations
  (is (equal? (make-instance 'rule-declaration
                             :label nil
                             :pattern (parse 'term "x")
                             :condition nil
                             :replacement (parse 'term "y"))
              (parse 'rule-declaration "x ⇒ y")))
  (is (equal? (make-instance 'rule-declaration
                             :label nil
                             :pattern (parse 'term "x")
                             :condition (parse 'term "c")
                             :replacement (parse 'term "y"))
              (parse 'rule-declaration "x ⇒ y | c")))
  (is (equal? (make-instance 'rule-declaration
                             :label '("foo" nil)
                             :pattern (parse 'term "x")
                             :condition nil
                             :replacement (parse 'term "y"))
              (parse 'rule-declaration "foo: x ⇒ y")))
  (is (equal? (make-instance 'rule-declaration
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

(test parse-equation-declarations
  (is (equal? (make-instance 'equation-declaration
                             :label nil
                             :left-pattern (parse 'term "x")
                             :right-pattern (parse 'term "y")
                             :condition nil)
              (parse 'equation-declaration "x = y")))
  (is (equal? (make-instance 'equation-declaration
                             :label "foo"
                             :left-pattern (parse 'term "x")
                             :right-pattern (parse 'term "y")
                             :condition (parse 'term "c"))
              (parse 'equation-declaration "foo: x = y | c")))
  (loop for expr in '("x = y" "x = y | c" "foo: x_:s, y_:t, x_ = y_")
        do (is (equal expr
                      (->> expr (parse 'equation-declaration) princ-to-string)))))
