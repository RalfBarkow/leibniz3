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

(in-package :leibniz.rewriting.tests)

(def-suite rewriting :in leibniz.tests:all-tests)

(in-suite rewriting)

(defparameter *signature*
  (signature (sort-graph "A" "𝔹")
             nil
             "an-A : A"
             "f(A) : A"
             "⊤ : 𝔹"
             "⊥ : 𝔹"))

(defun context-with-rule (signature rule)
  (context signature (rules signature rule)))

(test rule-application
  (is (equal? (term *signature* "f(an-A)")
              (rewrite-term (context-with-rule *signature*
                                               "a_:A, a_ ⇒ f(a_)")
                            (term *signature* "an-A"))))

  (is (equal? (term *signature* "f(an-A)")
              (rewrite-term (context-with-rule *signature*
                                               "a_:A, a_ ⇒ f(a_) | ⊤")
                            (term *signature* "an-A"))))
  (is (equal? (term *signature* "an-A")
              (rewrite-term (context-with-rule *signature*
                                               "a_:A, a_ ⇒ f(a_) | ⊥")
                            (term *signature* "an-A")))))
