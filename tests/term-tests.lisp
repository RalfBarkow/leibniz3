;;;; Term tests
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(defpackage leibniz.terms.tests
  (:use #:cl
        #:leibniz.infrastructure
        #:leibniz.declarations
        #:leibniz.sorts
        #:leibniz.operators
        #:leibniz.terms
        #:leibniz.parser
        #:fiveam)
  (:shadowing-import-from #:fiveam #:!)
  (:shadowing-import-from #:leibniz.sorts #:sort)
  (:import-from #:arrow-macros
                #:-> #:-<> #:->> #:-<>> #:<> #:some-> #:some->>)
  (:import-from #:serapeum #:dict))

(in-package :leibniz.terms.tests)

(def-suite terms :in leibniz.tests:all-tests)

(in-suite terms)

(defvar *s* (signature
             (sort-graph "A"
                         "A.1 ⊆ A"
                         "A.1.1 ⊆ A.1"
                         "A.2 ⊆ A"
                         "B"
                         "B.1 ⊆ B")
             "an-A : A"
             "an-A.1 : A.1"
             "an-A.1.1 : A.1.1"
             "an-A.2 : A.2"
             "f(A) : A"
             "f(A.1) : A.1"
             "f(A.2) : A.2"
             "a-B : B"
             "g(B.1) : B.1"))

(test op-terms
  (is (equal? (sorts-of (term *s* "an-A"))
              (list (sort "A"))))
  (is (equal? (sorts-of (term *s* "f(an-A)"))
              (list (sort "A"))))
  (is (equal? (sorts-of (term *s* "f(an-A.1)"))
              (list (sort "A.1"))))
  (is (equal? (sorts-of (term *s* "f(an-A.2)"))
              (list (sort "A.2"))))
  (is (equal? (sorts-of (term *s* "f(an-A.1.1)"))
              (list (sort "A.1"))))
  (signals no-matching-operator
    (term *s* "f(a-B)"))
  (signals no-matching-operator
    (term *s* "g(an-A)"))
  (signals no-matching-rank
    (term *s* "g(a-B)")))
