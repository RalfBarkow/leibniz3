;;;; Operator and signature tests
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(defpackage leibniz.operators.tests
  (:use #:cl
        #:leibniz.infrastructure
        #:leibniz.declarations
        #:leibniz.sorts
        #:leibniz.operators
        #:leibniz.parser
        #:fiveam)
  (:import-from #:leibniz.sorts.tests
                #:integer-addition-sort-graph)
  (:shadowing-import-from #:fiveam #:!)
  (:shadowing-import-from #:leibniz.sorts #:sort)
  (:import-from #:arrow-macros
                #:-> #:-<> #:->> #:-<>> #:<> #:some-> #:some->>)
  (:import-from #:serapeum #:dict))

(in-package :leibniz.operators.tests)

(def-suite operators :in leibniz.tests:all-tests)

(in-suite operators)

(defun incomplete-integer-addition-signature ()
  (-> (integer-addition-sort-graph)
    make-signature
    (add-op (parse-op-declaration "ℤ + ℤ : ℤ"))
    (add-op (parse-op-declaration "ℕ + ℕ : ℕ"))))

(defun integer-addition-signature ()
  (-> (incomplete-integer-addition-signature)
    (add-op (parse-op-declaration "ℕ + ℕ.nz : ℕ.nz"))
    (add-op (parse-op-declaration "ℕ.nz + ℕ.nz : ℕ.nz"))
    (add-op (parse-op-declaration "ℕ.nz + ℕ : ℕ.nz"))))

(defun ranks-in-order? (ranks)
  (loop for r on ranks
        while (cdr r)
        ;; Fail if any rank is smaller than its predecessor.
        when (leibniz.operators::rank<= (cadr r) (car r))
          return nil
        ;; Succeed if there was no failure.
        finally (return t)))

(test integer-addition-signature
  (is (= (-> (integer-addition-signature) ops length)
         1))
  (is (-> (integer-addition-signature)
        ops first
        leibniz.operators::ranks-of
        ranks-in-order?)))

(test integer-signature-errors
  (signals operator-not-monotonic
    (-> (incomplete-integer-addition-signature)
      (add-op (parse-op-declaration "ℕ.nz + ℕ : ℤ"))))
  (signals value-kind-mismatch
    (-> (incomplete-integer-addition-signature)
      (add-op (parse-op-declaration "ℕ.nz + ℕ : 𝔹"))))
  (signals sorts-in-same-kind
    (-> (incomplete-integer-addition-signature)
      (add-op (parse-op-declaration "ℕ * ℕ : ℕ.nz, ℕ")))))
