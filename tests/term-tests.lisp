;;;; Term tests
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(defpackage leibniz.terms.tests
  (:use #:cl
        #:leibniz.infrastructure
        #:leibniz.names
        #:leibniz.declarations
        #:leibniz.sorts
        #:leibniz.operators
        #:leibniz.terms
        #:leibniz.dsl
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

(defparameter *s* (signature
                   (sort-graph "A"
                               "A.1 ⊆ A"
                               "A.1.1 ⊆ A.1"
                               "A.2 ⊆ A"
                               "B"
                               "B.1 ⊆ B")
                   '()
                   "an-A : A"
                   "an-A.1 : A.1"
                   "an-A.1.1 : A.1.1"
                   "an-A.2 : A.2"
                   "f(A) : A"
                   "f(A.1) : A.1"
                   "f(A.2) : A.2"
                   "a-B : B"
                   "g(B.1) : B.1"
                   "h(A, B) : B"))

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

(defparameter *i* (signature
                   (sort-graph "ℕ ⊆ ℤ"
                               "zero ⊆ ℕ"
                               "ℕ.nz ⊆ ℕ"
                               "one ⊆ ℕ.nz"
                               "ℤ.nz ⊆ ℤ"
                               "ℕ.nz ⊆ ℤ.nz")
                   '("integers")
                   "ℤ + ℤ : ℤ"
                   "ℕ + ℕ : ℕ"
                   "ℕ + ℕ.nz : ℕ.nz"
                   "ℕ.nz + ℕ.nz : ℕ.nz"
                   "ℕ.nz + ℕ : ℕ.nz"))

(test integers
  (is (equal? (sorts-of (literal *i* 0))
              (list (sort "zero"))))
  (is (equal? (sorts-of (literal *i* 1))
              (list (sort "one"))))
  (is (equal? (sorts-of (literal *i* 42))
              (list (sort "ℕ.nz"))))
  (is (equal? (sorts-of (literal *i* -42))
              (list (sort "ℤ.nz")))))

(test matching
  (is (equal? (dict #'eq (name :var "a") (term *s* "an-A"))
              (match-term (sort-graph-of *s*)
                          (term *s* "f(a_:A)")
                          (term *s* "f(an-A)"))))
  (is (null (match-term (sort-graph-of *s*)
                        (term *s* "f(a_:A.1)")
                        (term *s* "f(an-A)"))))
  (is (equal? (dict #'eq (name :var "a") (term *s* "an-A.1.1"))
              (match-term (sort-graph-of *s*)
                          (term *s* "f(a_:A.1)")
                          (term *s* "f(an-A.1.1)"))))
  (is (equal? (dict #'eq (name :var "a") (term *s* "an-A.1"))
              (match-term (sort-graph-of *s*)
                          (term *s* "f(a_:A.1)")
                          (term *s* "f(an-A.1)"))))
  (is (equal? (dict #'eq
                    (name :var "a") (term *s* "an-A.1")
                    (name :var "b") (term *s* "a-B"))
              (match-term (sort-graph-of *s*)
                          (term *s* "h(a_:A, b_:B)")
                          (term *s* "h(an-A.1, a-B)")))))

(test substitution
  (is (equal? (term *s* "f(an-A)")
              (substitute-vars *s*
                               (term *s* "f(a_:A)")
                               (dict #'eq (name :var "a") (term *s* "an-A")))))
  (is (equal? (term *s* "h(an-A.1, a-B)")
              (substitute-vars *s*
                               (term *s* "h(a_:A, b_:B)")
                               (dict #'eq
                                     (name :var "a") (term *s* "an-A.1")
                                     (name :var "b") (term *s* "a-B"))))))
