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

(defvar *integers* (find-context "leibniz" "Integers"))

(defun reduce-in-integer-context (term)
  (let ((*context* *integers*))
    (reduce-term term)))

(test integer-arithmetic
  (is (equal? (term *integers* "3")
              (reduce-in-integer-context (term *integers* "1 + 2")))))
