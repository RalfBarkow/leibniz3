;;;; Rule and equation tests
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(defpackage leibniz.rules-equations.tests
  (:use #:cl
        #:leibniz.infrastructure
        #:leibniz.declarations
        #:leibniz.sorts
        #:leibniz.operators
        #:leibniz.terms
        #:leibniz.rules-equations
        #:leibniz.dsl
        #:leibniz.parser
        #:fiveam)
  (:shadowing-import-from #:fiveam #:!)
  (:shadowing-import-from #:leibniz.sorts #:sort)
  (:shadowing-import-from #:leibniz.dsl #:ops)
  (:import-from #:arrow-macros
                #:-> #:-<> #:->> #:-<>> #:<> #:some-> #:some->>)
  (:import-from #:serapeum #:dict))

(in-package :leibniz.rules-equations.tests)

(def-suite rules-equations :in leibniz.tests:all-tests)

(in-suite rules-equations)

(defparameter *signature-without-boolean*
  (signature (sort-graph "A")
             (ops "an-A : A"
                  "f(A) : A")))

(defparameter *signature-with-boolean*
  (signature (sort-graph "A"
                         "𝔹")
             (ops "an-A : A"
                  "f(A) : A"
                  "⊤ : 𝔹"
                  "⊥ : 𝔹")))

(defparameter *true* (term *signature-with-boolean* "⊤"))

(test booleans-for-conditions
  (signals no-booleans-in-signature
    (rule *signature-without-boolean*
          "a_:A, a_ ⇒ f(a_) | ⊤"))
  (signals no-booleans-in-signature
    (equation *signature-without-boolean*
           "a_:A, a_ = f(a_) | ⊤"))
  (is (equal? *true*
              (condition-of
               (rule *signature-with-boolean*
                     "a_:A, a_ ⇒ f(a_) | ⊤"))))
  (is (equal? *true*
              (condition-of
               (equation *signature-with-boolean*
                         "a_:A, a_ = f(a_) | ⊤"))))
  (signals condition-not-boolean
    (rule *signature-with-boolean*
          "a_:A, a_ ⇒ f(a_) | a_")))
