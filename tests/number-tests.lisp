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
  (:shadowing-import-from #:fiveam #:! #:for-all)
  (:shadowing-import-from #:leibniz.sorts #:sort)
  (:import-from #:leibniz.tests #:gen-term)
  (:import-from #:arrow-macros
                #:-> #:-<> #:->> #:-<>> #:<> #:some-> #:some->>)
  (:import-from #:serapeum #:dict))

(in-package :leibniz.numbers.tests)

(def-suite numbers :in leibniz.tests:all-tests)

(in-suite numbers)

;; Integers

(defparameter *integers*
  (page-context :hyperbook "number-tests"
                :page "integers-with-non-literal"
                :imports '(("leibniz-examples" . "Integers"))
                :ops '("an-integer : ℕ")))

(test integer-arithmetic
  (is (equal? (term *integers* "3")
              (rewrite-term (term *integers* "1 + 2"))))
  (is (equal? (term *integers* "3")
              (reduce-term (term *integers* "1 + 2"))))
  (is (equal? (term *integers* "1 + an-integer")
              (rewrite-term (term *integers* "1 + an-integer"))))
  (is (equal? (term *integers* "1 + 2 + an-integer")
              (rewrite-term (term *integers* "1 + 2 + an-integer"))))
  (is (equal? (term *integers* "3 + an-integer")
              (reduce-term (term *integers* "1 + 2 + an-integer"))))
  (is (equal? (term *integers* "an-integer + 1 + 2")
              (reduce-term (term *integers* "an-integer + 1 + 2"))))
  (is (equal? (term *integers* "1 + an-integer + 2")
              (reduce-term (term *integers* "1 + an-integer + 2"))))
  (is (equal? (term *integers* "-1")
              (rewrite-term (term *integers* "1 - 2"))))
  (is (equal? (term *integers* "6")
              (rewrite-term (term *integers* "2 × 3"))))
  (is (equal? (term *integers* "2")
              (rewrite-term (term *integers* "5 div 2"))))
  (is (equal? (term *integers* "1")
              (rewrite-term (term *integers* "5 rem 2"))))
  (is (equal? (term *integers* "8")
              (rewrite-term (term *integers* "2^(3)")))))

(test integer-comparison
  (is (equal? (term *integers* "⊤")
              (rewrite-term (term *integers* "2 < 3"))))
  (is (equal? (term *integers* "⊤")
              (rewrite-term (term *integers* "3 > 2"))))
  (is (equal? (term *integers* "⊤")
              (rewrite-term (term *integers* "2 ≤ 3"))))
  (is (equal? (term *integers* "⊤")
              (rewrite-term (term *integers* "3 ≥ 2"))))
  (is (equal? (term *integers* "⊤")
              (rewrite-term (term *integers* "2 ≤ 2"))))
  (is (equal? (term *integers* "⊤")
              (rewrite-term (term *integers* "2 ≥ 2"))))
  (is (equal? (term *integers* "⊥")
              (rewrite-term (term *integers* "3 < 2"))))
  (is (equal? (term *integers* "⊥")
              (rewrite-term (term *integers* "2 > 3"))))
  (is (equal? (term *integers* "⊥")
              (rewrite-term (term *integers* "3 ≤ 2"))))
  (is (equal? (term *integers* "⊥")
              (rewrite-term (term *integers* "2 ≥ 3")))))

(test random-integer-terms
  (dolist (sort-name '("ℤ" "ℕ" "ℤ.nz" "ℕ.nz"))
    (for-all ((int-term (gen-term (sort *integers* sort-name))))
      (is (is-subsort? (first (sorts-of int-term))
                       (sort *integers* sort-name)))
      (is (is-subsort? (first (sorts-of (reduce-term int-term)))
                       (first (sorts-of int-term)))))))

;; Rationals

(defparameter *rationals*
  (page-context :hyperbook "number-tests"
                :page "rationals-with-non-literals"
                :imports '(("leibniz-examples" . "Rational numbers"))
                :ops '("an-integer : ℕ"
                       "a-rational : ℚ")))

(test rational-sorts
  (is (equal? (kind (sort *rationals* "ℚ"))
              (first (sorts-of (term *rationals* "1 ÷ 0"))))))

(test rational-arithmetic
  (is (equal? (term *rationals* "1")
              (rewrite-term (term *rationals* "1/3 + 2/3"))))
  (is (equal? (term *rationals* "a-rational + 1/3")
              (rewrite-term (term *rationals* "a-rational + 1/3"))))
  (is (equal? (term *rationals* "-2/3")
              (rewrite-term (term *rationals* "1/3 - 1"))))
  (is (equal? (term *rationals* "1/12")
              (rewrite-term (term *rationals* "1/3 × 1/4"))))
  (is (equal? (term *rationals* "-7/5")
              (reduce-term (term *rationals* "1/5 ÷ -(1/7)"))))
  (is (equal? (term *rationals* "1")
              (rewrite-term (term *rationals* "1/3^(0)"))))
  (is (equal? (term *rationals* "1/9")
              (rewrite-term (term *rationals* "1/3^(2)")))))

(test rational-comparison
  (is (equal? (term *rationals* "⊤")
              (rewrite-term (term *rationals* "2/5 < 2/3"))))
  (is (equal? (term *rationals* "⊤")
              (rewrite-term (term *rationals* "2/3 > 2/5"))))
  (is (equal? (term *rationals* "⊤")
              (rewrite-term (term *rationals* "2/5 ≤ 2/3"))))
  (is (equal? (term *rationals* "⊤")
              (rewrite-term (term *rationals* "2/3 ≥ 2/5"))))
  (is (equal? (term *rationals* "⊤")
              (rewrite-term (term *rationals* "2/3 ≤ 2/3"))))
  (is (equal? (term *rationals* "⊤")
              (rewrite-term (term *rationals* "2/3 ≥ 2/3"))))
  (is (equal? (term *rationals* "⊥")
              (rewrite-term (term *rationals* "2/3 < 2/5"))))
  (is (equal? (term *rationals* "⊥")
              (rewrite-term (term *rationals* "2/5 > 2/3"))))
  (is (equal? (term *rationals* "⊥")
              (rewrite-term (term *rationals* "2/3 ≤ 2/5"))))
  (is (equal? (term *rationals* "⊥")
              (rewrite-term (term *rationals* "2/5 ≥ 2/3")))))

(test random-rational-terms
  (dolist (sort-name '("ℚ" "ℚ.p"))
    (for-all ((rational-term (gen-term (sort *rationals* sort-name))))
      (is (is-subsort? (first (sorts-of rational-term))
                       (sort *rationals* sort-name)))
      (is (is-subsort? (first (sorts-of (reduce-term rational-term)))
                       (first (sorts-of rational-term)))))))

;; Floats

(defparameter *floats*
  (page-context :hyperbook "number-tests"
                :page "floats-with-non-literals"
                :imports '(("leibniz-examples" . "Floating-point numbers"))
                :ops '("a-float : FP64")))

(test float-arithmetic
  (is (equal? (term *floats* "1.0")
              (rewrite-term (term *floats* "0.5 +. 0.5"))))
  (is (equal? (term *floats* "a-float +. 1.0")
              (rewrite-term (term *floats* "a-float +. 1.0"))))
  (is (equal? (term *floats* "-1.0")
              (rewrite-term (term *floats* "1.0 -. 2.0"))))
  (is (equal? (term *floats* "2.0")
              (rewrite-term (term *floats* "1.0 ×. 2.0"))))
  (is (equal? (term *floats* "0.5")
              (reduce-term (term *floats* "1.0 ÷. 2.0"))))
  (is (equal? (term *floats* "4.0")
              (rewrite-term (term *floats* "expt.(2.0, 2)"))))
  (is (equal? (term *floats* "4.0")
              (rewrite-term (term *floats* "expt.(2.0, 2.0)")))))

(test float-comparison
  (is (equal? (term *floats* "⊤")
              (rewrite-term (term *floats* "0.4 < 0.6"))))
  (is (equal? (term *floats* "⊤")
              (rewrite-term (term *floats* "0.6 > 0.4"))))
  (is (equal? (term *floats* "⊤")
              (rewrite-term (term *floats* "0.4 ≤ 0.6"))))
  (is (equal? (term *floats* "⊤")
              (rewrite-term (term *floats* "0.6 ≥ 0.4"))))
  (is (equal? (term *floats* "⊤")
              (rewrite-term (term *floats* "0.6 ≤ 0.6"))))
  (is (equal? (term *floats* "⊤")
              (rewrite-term (term *floats* "0.6 ≥ 0.6"))))
  (is (equal? (term *floats* "⊥")
              (rewrite-term (term *floats* "0.6 < 0.4"))))
  (is (equal? (term *floats* "⊥")
              (rewrite-term (term *floats* "0.4 > 0.6"))))
  (is (equal? (term *floats* "⊥")
              (rewrite-term (term *floats* "0.6 ≤ 0.4"))))
  (is (equal? (term *floats* "⊥")
              (rewrite-term (term *floats* "0.4 ≥ 0.6")))))

(test random-float-terms
  (dolist (sort-name '("FP64" "FP64.number"))
    (for-all ((float-term (gen-term (sort *floats* sort-name))))
      (is (is-subsort? (first (sorts-of float-term))
                       (sort *floats* sort-name)))
      ;; TODO: Floating-point rewriting raises overflow errors, which need
      ;;       to be handled somewhow.
      ;; (is (is-subsort? (first (sorts-of (reduce-term float-term)))
      ;;                  (first (sorts-of float-term))))
      )))
