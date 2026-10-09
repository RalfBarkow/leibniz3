;;;; Tests for number terms
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(defpackage leibniz.numbers.tests
  (:use #:cl
        #:leibniz.infrastructure
        #:leibniz.declarations
        #:leibniz.sorts
        #:leibniz.operators
        #:leibniz.terms
        #:leibniz.rules-equations
        #:leibniz.contexts
        #:leibniz.rewriting
        #:leibniz.dsl
        #:leibniz.parser
        #:fiveam)
  (:shadowing-import-from #:fiveam #:!)
  (:shadowing-import-from #:leibniz.sorts #:sort)
  (:import-from #:arrow-macros
                #:-> #:-<> #:->> #:-<>> #:<> #:some-> #:some->>)
  (:import-from #:serapeum #:dict))

(in-package :leibniz.numbers.tests)

(def-suite numbers :in leibniz.tests:all-tests)

(in-suite numbers)

;; Integers

(defparameter *integers*
  (context :hyperbook "number-tests"
           :page "integers-with-non-literal"
           :imports '(("leibniz" . "Integers"))
           :ops '("an-integer : ℕ")))

(test integer-arithmetic
  (is (equal? (term *integers* "3")
              (rewrite-term *integers* (term *integers* "1 + 2"))))
  (is (equal? (term *integers* "3")
              (reduce-term *integers* (term *integers* "1 + 2"))))
  (is (equal? (term *integers* "1 + an-integer")
              (rewrite-term *integers* (term *integers* "1 + an-integer"))))
  (is (equal? (term *integers* "1 + 2 + an-integer")
              (rewrite-term *integers* (term *integers* "1 + 2 + an-integer"))))
  (is (equal? (term *integers* "3 + an-integer")
              (reduce-term *integers* (term *integers* "1 + 2 + an-integer"))))
  (is (equal? (term *integers* "an-integer + 1 + 2")
              (reduce-term *integers* (term *integers* "an-integer + 1 + 2"))))
  (is (equal? (term *integers* "1 + an-integer + 2")
              (reduce-term *integers* (term *integers* "1 + an-integer + 2"))))
  (is (equal? (term *integers* "-1")
              (rewrite-term *integers* (term *integers* "1 - 2"))))
  (is (equal? (term *integers* "6")
              (rewrite-term *integers* (term *integers* "2 × 3"))))
  (is (equal? (term *integers* "2")
              (rewrite-term *integers* (term *integers* "5 div 2"))))
  (is (equal? (term *integers* "1")
              (rewrite-term *integers* (term *integers* "5 rem 2"))))
  (is (equal? (term *integers* "8")
              (rewrite-term *integers* (term *integers* "2^(3)")))))

(test integer-comparison
  (is (equal? (term *integers* "⊤")
              (rewrite-term *integers* (term *integers* "2 < 3"))))
  (is (equal? (term *integers* "⊤")
              (rewrite-term *integers* (term *integers* "3 > 2"))))
  (is (equal? (term *integers* "⊤")
              (rewrite-term *integers* (term *integers* "2 ≤ 3"))))
  (is (equal? (term *integers* "⊤")
              (rewrite-term *integers* (term *integers* "3 ≥ 2"))))
  (is (equal? (term *integers* "⊤")
              (rewrite-term *integers* (term *integers* "2 ≤ 2"))))
  (is (equal? (term *integers* "⊤")
              (rewrite-term *integers* (term *integers* "2 ≥ 2"))))
  (is (equal? (term *integers* "⊥")
              (rewrite-term *integers* (term *integers* "3 < 2"))))
  (is (equal? (term *integers* "⊥")
              (rewrite-term *integers* (term *integers* "2 > 3"))))
  (is (equal? (term *integers* "⊥")
              (rewrite-term *integers* (term *integers* "3 ≤ 2"))))
  (is (equal? (term *integers* "⊥")
              (rewrite-term *integers* (term *integers* "2 ≥ 3")))))

;; Rationals

(defparameter *rationals*
  (context :hyperbook "number-tests"
           :page "rationals-with-non-literals"
           :imports '(("leibniz" . "Rational numbers"))
           :ops '("an-integer : ℕ"
                  "a-rational : ℚ")))

(test rational-arithmetic
  (is (equal? (term *rationals* "1")
              (rewrite-term *rationals* (term *rationals* "1/3 + 2/3"))))
  (is (equal? (term *rationals* "a-rational + 1/3")
              (rewrite-term *rationals* (term *rationals* "a-rational + 1/3"))))
  (is (equal? (term *rationals* "-2/3")
              (rewrite-term *rationals* (term *rationals* "1/3 - 1"))))
  (is (equal? (term *rationals* "1/12")
              (rewrite-term *rationals* (term *rationals* "1/3 × 1/4"))))
  (is (equal? (term *rationals* "-7/5")
              (reduce-term *rationals* (term *rationals* "1/5 ÷ -(1/7)"))))
  (is (equal? (term *rationals* "1")
              (rewrite-term *rationals* (term *rationals* "1/3^(0)"))))
  (is (equal? (term *rationals* "1/9")
              (rewrite-term *rationals* (term *rationals* "1/3^(2)")))))

(test rational-comparison
  (is (equal? (term *rationals* "⊤")
              (rewrite-term *rationals* (term *rationals* "2/5 < 2/3"))))
  (is (equal? (term *rationals* "⊤")
              (rewrite-term *rationals* (term *rationals* "2/3 > 2/5"))))
  (is (equal? (term *rationals* "⊤")
              (rewrite-term *rationals* (term *rationals* "2/5 ≤ 2/3"))))
  (is (equal? (term *rationals* "⊤")
              (rewrite-term *rationals* (term *rationals* "2/3 ≥ 2/5"))))
  (is (equal? (term *rationals* "⊤")
              (rewrite-term *rationals* (term *rationals* "2/3 ≤ 2/3"))))
  (is (equal? (term *rationals* "⊤")
              (rewrite-term *rationals* (term *rationals* "2/3 ≥ 2/3"))))
  (is (equal? (term *rationals* "⊥")
              (rewrite-term *rationals* (term *rationals* "2/3 < 2/5"))))
  (is (equal? (term *rationals* "⊥")
              (rewrite-term *rationals* (term *rationals* "2/5 > 2/3"))))
  (is (equal? (term *rationals* "⊥")
              (rewrite-term *rationals* (term *rationals* "2/3 ≤ 2/5"))))
  (is (equal? (term *rationals* "⊥")
              (rewrite-term *rationals* (term *rationals* "2/5 ≥ 2/3")))))

;; Floats

(defparameter *floats*
  (context :hyperbook "number-tests"
           :page "floats-with-non-literals"
           :imports '(("leibniz" . "Floating-point numbers"))
           :ops '("a-float : FP64")))

(test float-arithmetic
  (is (equal? (term *floats* "1.0")
              (rewrite-term *floats* (term *floats* "0.5 +. 0.5"))))
  (is (equal? (term *floats* "a-float +. 1.0")
              (rewrite-term *floats* (term *floats* "a-float +. 1.0"))))
  (is (equal? (term *floats* "-1.0")
              (rewrite-term *floats* (term *floats* "1.0 -. 2.0"))))
  (is (equal? (term *floats* "2.0")
              (rewrite-term *floats* (term *floats* "1.0 ×. 2.0"))))
  (is (equal? (term *floats* "0.5")
              (reduce-term *floats* (term *floats* "1.0 ÷. 2.0"))))
  (is (equal? (term *floats* "4.0")
              (rewrite-term *floats* (term *floats* "expt.(2.0, 2)"))))
  (is (equal? (term *floats* "4.0")
              (rewrite-term *floats* (term *floats* "expt.(2.0, 2.0)")))))

(test float-comparison
  (is (equal? (term *floats* "⊤")
              (rewrite-term *floats* (term *floats* "0.4 < 0.6"))))
  (is (equal? (term *floats* "⊤")
              (rewrite-term *floats* (term *floats* "0.6 > 0.4"))))
  (is (equal? (term *floats* "⊤")
              (rewrite-term *floats* (term *floats* "0.4 ≤ 0.6"))))
  (is (equal? (term *floats* "⊤")
              (rewrite-term *floats* (term *floats* "0.6 ≥ 0.4"))))
  (is (equal? (term *floats* "⊤")
              (rewrite-term *floats* (term *floats* "0.6 ≤ 0.6"))))
  (is (equal? (term *floats* "⊤")
              (rewrite-term *floats* (term *floats* "0.6 ≥ 0.6"))))
  (is (equal? (term *floats* "⊥")
              (rewrite-term *floats* (term *floats* "0.6 < 0.4"))))
  (is (equal? (term *floats* "⊥")
              (rewrite-term *floats* (term *floats* "0.4 > 0.6"))))
  (is (equal? (term *floats* "⊥")
              (rewrite-term *floats* (term *floats* "0.6 ≤ 0.4"))))
  (is (equal? (term *floats* "⊥")
              (rewrite-term *floats* (term *floats* "0.4 ≥ 0.6")))))
