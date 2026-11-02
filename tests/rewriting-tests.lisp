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

(defparameter *signature*
  (signature
      (sort-graph "A" "𝔹")
    (ops "an-A : A"
         "f(A) : A"
         "⊤ : 𝔹"
         "⊥ : 𝔹")))

(defparameter *context* (context *signature*))

(defun context-with-rule (rule)
  (context *signature*
    (rules (list rule))))

(defun test-rewrite (rule term result)
  (let ((context (context-with-rule rule)))
    (equal? (term context result)
            (rewrite-term (term context term)))))

(test rule-application
  (is (test-rewrite "a_:A, a_ ⇒ f(a_)" "an-A" "f(an-A)"))
  (is (test-rewrite "a_:A, a_ ⇒ f(a_) | ⊤" "an-A" "f(an-A)"))
  (is (test-rewrite "a_:A, a_ ⇒ f(a_) | ⊥" "an-A" "an-A")))
