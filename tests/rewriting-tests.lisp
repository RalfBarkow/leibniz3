;;;; Rewriting tests
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(defpackage leibniz.rewriting.tests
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

(in-package :leibniz.rewriting.tests)

(def-suite rewriting :in leibniz.tests:all-tests)

(in-suite rewriting)

(defparameter *context*
  (context :hyperbook "rewriting-tests"
           :page "base"
           :sorts '("A" "𝔹")
           :ops '("an-A : A"
                  "f(A) : A"
                  "⊤ : 𝔹"
                  "⊥ : 𝔹")))

(defun context-with-rule (rule)
  (context :hyperbook "rewriting-tests"
           :page rule
           :imports '(("rewriting-tests" . "base"))
           :rules (list rule)))

(test rule-application
  (is (equal? (term *context* "f(an-A)")
              (rewrite-term (context-with-rule "a_:A, a_ ⇒ f(a_)")
                            (term *context* "an-A"))))

  (is (equal? (term *context* "f(an-A)")
              (rewrite-term (context-with-rule "a_:A, a_ ⇒ f(a_) | ⊤")
                            (term *context* "an-A"))))
  (is (equal? (term *context* "an-A")
              (rewrite-term (context-with-rule "a_:A, a_ ⇒ f(a_) | ⊥")
                            (term *context* "an-A")))))
