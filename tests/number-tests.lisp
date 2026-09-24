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

(defparameter *integers* (find-context "leibniz" "Integers"))

(test integer-arithmetic
  (is (equal? (term *integers* "3")
              (rewrite-term *integers* (term *integers* "1 + 2"))))
  (is (equal? (term *integers* "3")
              (reduce-term *integers* (term *integers* "1 + 2"))))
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
