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

(defparameter *i* (signature
                   (sort-graph "ℕ ⊆ ℤ"
                               "zero ⊆ ℕ"
                               "ℕ.nz ⊆ ℕ"
                               "one ⊆ ℕ.nz"
                               "ℤ.nz ⊆ ℤ"
                               "ℕ.nz ⊆ ℤ.nz"
                               "𝔹")
                   '("integers")
                   "ℤ + ℤ : ℤ"
                   "ℕ + ℕ : ℕ"
                   "ℕ + ℕ.nz : ℕ.nz"
                   "ℕ.nz + ℕ.nz : ℕ.nz"
                   "ℕ.nz + ℕ : ℕ.nz"
                   "ℤ - ℤ : ℤ"
                   "an-Integer : ℤ"
                   "ℤ < ℤ : 𝔹"
                   "⊤ : 𝔹"
                   "⊥ : 𝔹"))

(test integer-arithmetic
  (is (equal? (term *i* "3")
              (apply-rule (rule *i* "x_:ℤ + y_:ℤ ⇒ Lisp:(cl:+ x_ y_)")
                          (term *i* "1 + 2"))))
  (is (equal? (term *i* "an-Integer + 2")
              (apply-rule (rule *i* "x_:ℤ + y_:ℤ ⇒ Lisp:(cl:+ x_ y_)")
                          (term *i* "an-Integer + 2"))))
  (is (equal? (term *i* "1 + an-Integer")
              (apply-rule (rule *i* "x_:ℤ + y_:ℤ ⇒ Lisp:(cl:+ x_ y_)")
                          (term *i* "1 + an-Integer"))))
  (is (equal? (term *i* "⊤")
              (apply-rule (rule *i* "x_:ℤ < y_:ℤ ⇒ Lisp:(cl:< x_ y_)")
                          (term *i* "2 < 3"))))
  (is (equal? (term *i* "⊥")
              (apply-rule (rule *i* "x_:ℤ < y_:ℤ ⇒ Lisp:(cl:< x_ y_)")
                          (term *i* "3 < 2")))))
