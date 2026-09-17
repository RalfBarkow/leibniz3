;;;; Rule and axiom tests
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(defpackage leibniz.rules-axioms.tests
  (:use #:cl
        #:leibniz.infrastructure
        #:leibniz.declarations
        #:leibniz.sorts
        #:leibniz.operators
        #:leibniz.terms
        #:leibniz.rules-axioms
        #:leibniz.dsl
        #:leibniz.parser
        #:fiveam)
  (:shadowing-import-from #:fiveam #:!)
  (:shadowing-import-from #:leibniz.sorts #:sort)
  (:import-from #:arrow-macros
                #:-> #:-<> #:->> #:-<>> #:<> #:some-> #:some->>)
  (:import-from #:serapeum #:dict))

(in-package :leibniz.rules-axioms.tests)

(def-suite rules-axioms :in leibniz.tests:all-tests)

(in-suite rules-axioms)

(defparameter *signature-without-boolean*
  (signature (sort-graph "A")
             nil
             "an-A : A"
             "f(A) : A"))

(defparameter *signature-with-boolean*
  (signature (sort-graph "A" "𝔹")
             nil
             "an-A : A"
             "f(A) : A"
             "⊤ : 𝔹"
             "⊥ : 𝔹"))

(defparameter *true* (term *signature-with-boolean* "⊤"))

(defparameter *rules*
  (rules *signature-without-boolean*
         "a_:A, a_ ⇒ f(a_)"))

(defparameter *axioms*
  (axioms *signature-without-boolean*
          "a_:A, a_ = f(a_)"))

(test booleans-for-conditions
  (signals no-booleans-in-signature
    (rule *signature-without-boolean*
          "a_:A, a_ ⇒ f(a_) | ⊤"))
  (signals no-booleans-in-signature
    (axiom *signature-without-boolean*
           "a_:A, a_ = f(a_) | ⊤"))
  (is (equal? *true*
              (condition-of
               (rule *signature-with-boolean*
                     "a_:A, a_ ⇒ f(a_) | ⊤"))))
  (is (equal? *true*
              (condition-of
               (axiom *signature-with-boolean*
                      "a_:A, a_ = f(a_) | ⊤"))))
  (signals condition-not-boolean
    (rule *signature-with-boolean*
          "a_:A, a_ ⇒ f(a_) | a_")))

(test rule-application
  (is (equal? (term *signature-with-boolean* "f(an-A)")
              (apply-rule (rule *signature-with-boolean*
                                "a_:A, a_ ⇒ f(a_)")
                          (term *signature-with-boolean*
                                "an-A"))))
  (is (equal? (term *signature-with-boolean* "f(an-A)")
              (apply-rule (rule *signature-with-boolean*
                                "a_:A, a_ ⇒ f(a_) | ⊤")
                          (term *signature-with-boolean*
                                "an-A"))))
  (is (equal? (term *signature-with-boolean* "an-A")
              (apply-rule (rule *signature-with-boolean*
                                "a_:A, a_ ⇒ f(a_) | ⊥")
                          (term *signature-with-boolean*
                                "an-A")))))
