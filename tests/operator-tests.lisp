;;;; Operator and signature tests
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(defpackage leibniz.operators.tests
  (:use #:cl
        #:leibniz.infrastructure
        #:leibniz.declarations
        #:leibniz.sorts
        #:leibniz.operators
        #:leibniz.dsl
        #:leibniz.parser
        #:fiveam)
  (:import-from #:leibniz.sorts.tests
                #:integer-sort-graph)
  (:shadowing-import-from #:fiveam #:!)
  (:shadowing-import-from #:leibniz.sorts #:sort)
  (:shadowing-import-from #:leibniz.dsl #:ops)
  (:import-from #:arrow-macros
                #:-> #:-<> #:->> #:-<>> #:<> #:some-> #:some->>)
  (:import-from #:serapeum #:dict))

(in-package :leibniz.operators.tests)

(def-suite operators :in leibniz.tests:all-tests)

(in-suite operators)

(defun incomplete-integer-addition-signature ()
  (signature (integer-sort-graph)
             (ops "ℤ + ℤ : ℤ"
                  "ℕ + ℕ : ℕ")
             (builtins "integers")))

(defun integer-addition-signature ()
  (signature (integer-sort-graph)
             (ops "ℤ + ℤ : ℤ"
                  "ℕ + ℕ : ℕ"
                  "ℕ + ℕ.nz : ℕ.nz"
                  "ℕ.nz + ℕ.nz : ℕ.nz"
                  "ℕ.nz + ℕ : ℕ.nz")
             (builtins "integers")))

(defun ranks-in-order? (ranks)
  (loop for r on ranks
        while (cdr r)
        ;; Fail if any rank is smaller than its predecessor.
        when (leibniz.operators::rank<= (cadr r) (car r))
          return nil
        ;; Succeed if there was no failure.
        finally (return t)))

(test integer-addition-signature
  (is (= (-> (integer-addition-signature) leibniz.operators:ops length)
         1))
  (is (-> (integer-addition-signature)
        leibniz.operators:ops first
        leibniz.operators::ranks-of
        ranks-in-order?)))

(test integer-signature-errors
  (signals operator-not-monotonic
    (-> (incomplete-integer-addition-signature)
      (leibniz.operators::add-op (parse-op-declaration "ℕ.nz + ℕ : ℤ"))))
  (signals value-kind-mismatch
    (-> (incomplete-integer-addition-signature)
      (leibniz.operators::add-op (parse-op-declaration "ℕ.nz + ℕ : 𝔹"))))
  (signals sorts-in-same-kind
    (-> (incomplete-integer-addition-signature)
      (leibniz.operators::add-op (parse-op-declaration "ℕ * ℕ : ℕ.nz : ℕ")))))
