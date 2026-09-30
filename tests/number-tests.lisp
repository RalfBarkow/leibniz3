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
        #:leibniz.rules-axioms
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

(defparameter *context*
  (context :hyperbook "number-tests"
           :page "with-non-literal"
           :imports '(("leibniz" . "Integers"))
           :ops '("an-integer : ℕ")))

(test integer-arithmetic
  (is (equal? (term *context* "3")
              (rewrite-term *context* (term *context* "1 + 2"))))
  (is (equal? (term *context* "3")
              (reduce-term *context* (term *context* "1 + 2"))))
  (is (equal? (term *context* "1 + an-integer")
              (rewrite-term *context* (term *context* "1 + an-integer"))))
  (is (equal? (term *context* "1 + 2 + an-integer")
              (rewrite-term *context* (term *context* "1 + 2 + an-integer"))))
  (is (equal? (term *context* "3 + an-integer")
              (reduce-term *context* (term *context* "1 + 2 + an-integer"))))
  (is (equal? (term *context* "an-integer + 1 + 2")
              (reduce-term *context* (term *context* "an-integer + 1 + 2"))))
  (is (equal? (term *context* "1 + an-integer + 2")
              (reduce-term *context* (term *context* "1 + an-integer + 2"))))
  (is (equal? (term *context* "-1")
              (rewrite-term *context* (term *context* "1 - 2"))))
  (is (equal? (term *context* "6")
              (rewrite-term *context* (term *context* "2 × 3"))))
  (is (equal? (term *context* "2")
              (rewrite-term *context* (term *context* "5 div 2"))))
  (is (equal? (term *context* "1")
              (rewrite-term *context* (term *context* "5 rem 2"))))
  (is (equal? (term *context* "8")
              (rewrite-term *context* (term *context* "2^(3)")))))

(test integer-comparison
  (is (equal? (term *context* "⊤")
              (rewrite-term *context* (term *context* "2 < 3"))))
  (is (equal? (term *context* "⊤")
              (rewrite-term *context* (term *context* "3 > 2"))))
  (is (equal? (term *context* "⊤")
              (rewrite-term *context* (term *context* "2 ≤ 3"))))
  (is (equal? (term *context* "⊤")
              (rewrite-term *context* (term *context* "3 ≥ 2"))))
  (is (equal? (term *context* "⊤")
              (rewrite-term *context* (term *context* "2 ≤ 2"))))
  (is (equal? (term *context* "⊤")
              (rewrite-term *context* (term *context* "2 ≥ 2"))))
  (is (equal? (term *context* "⊥")
              (rewrite-term *context* (term *context* "3 < 2"))))
  (is (equal? (term *context* "⊥")
              (rewrite-term *context* (term *context* "2 > 3"))))
  (is (equal? (term *context* "⊥")
              (rewrite-term *context* (term *context* "3 ≤ 2"))))
  (is (equal? (term *context* "⊥")
              (rewrite-term *context* (term *context* "2 ≥ 3")))))
