;;;; Sort graph tests
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(defpackage leibniz.sorts.tests
  (:use #:cl
        #:leibniz.infrastructure
        #:leibniz.declarations
        #:leibniz.sorts
        #:leibniz.parser
        #:leibniz.dsl
        #:fiveam)
  (:shadowing-import-from #:fiveam #:!)
  (:shadowing-import-from #:leibniz.sorts #:sort)
  (:import-from #:arrow-macros
                #:-> #:-<> #:->> #:-<>> #:<> #:some-> #:some->>)
  (:import-from #:serapeum #:dict))

(in-package :leibniz.sorts.tests)

(def-suite sort-graphs :in leibniz.tests:all-tests)

(in-suite sort-graphs)

(defun set-equal (a b)
  (null (set-exclusive-or a b)))

(defun make-example ()
  (sort-graph "A"
              "A.1 ⊆ A"
              "A.1.1 ⊆ A.1"
              "A.2 ⊆ A"
              "B"
              "B.1 ⊆ B"
              "B.2 ⊆ B"
              "B.b ⊆ B.1"
              "B.b ⊆ B.2"))

(test example
  (is (set-equal (mapcar #'sort '("A" "A.1" "A.1.1" "A.2"
                                  "B" "B.1" "B.2" "B.b"))
                 (sorts (make-example))))
  (is (set-equal (mapcar #'sort '("A.1" "A.2"))
                 (direct-subsorts (make-example) (sort "A"))))
  (is (set-equal (mapcar #'sort '("A.1.1"))
                 (direct-subsorts (make-example) (sort "A.1"))))
  (is (set-equal (mapcar #'sort '("A.1" "A.1.1" "A.2"))
                 (subsorts (make-example) (sort "A"))))
  (is (set-equal (mapcar #'sort '("A" "A.1"))
                 (supersorts (make-example) (sort "A.1.1"))))
  (is (set-equal (mapcar #'sort '("A" "A.1" "A.1.1" "A.2"))
                 (elements-of (kind (make-example) (sort "A")))))
  (is (set-equal (mapcar #'sort '("B.1" "B.2"))
                 (direct-subsorts (make-example) (sort "B"))))
  (is (set-equal (mapcar #'sort '("B.1" "B.2" "B.b"))
                 (subsorts (make-example) (sort "B"))))
  (is (set-equal (mapcar #'sort '("B" "B.1" "B.2"))
                 (supersorts (make-example) (sort "B.b"))))
  (is (set-equal (mapcar #'sort '("A" "B"))
                 (topsorts (make-example))))
  (is (set-equal (mapcar #'sort '("A"))
                 (let ((sg (make-example)))
                   (topsorts sg (kind sg (sort "A"))))))
  (is (set-equal (mapcar #'sort '("B"))
                 (let ((sg (make-example)))
                   (topsorts sg (kind sg (sort "B"))))))
  (signals cycle-in-subsort-relations
    (add-subsort-relation (make-example) (sort "B") (sort "B.1")))
  (signals cycle-in-subsort-relations
    (add-subsort-relation (make-example) (sort "B") (sort "B.b"))))

(defun in-topological-order? (sg sorts)
  (loop for s on sorts
        while (cdr s)
        when (is-subsort? sg (car s) (cadr s))
          return nil
        finally (return t)))

(test traversal
  ;; Compute subsorts by depth-first traversal
  (is (set-equal (subsorts (make-example) (sort "B"))
                 (let (subsorts*)
                   (traverse-subsorts-depth-first (make-example) (sort "B")
                                                  #'(lambda (sort) (push sort subsorts*)))
                   subsorts*)))
  ;; Compute subsorts by upwards traversal
  (is (set-equal (subsorts (make-example) (sort "B"))
                 (let (subsorts*)
                   (traverse-subsorts-upwards (make-example) (sort "B")
                                              #'(lambda (sort) (push sort subsorts*)))
                   subsorts*)))
  ;; Verify that upwards traversal respects topological order
  (is (let ((sg (make-example))
            sorts)
        (traverse-subsorts-upwards sg (sort "B")
                                   #'(lambda (sort)
                                       (push sort sorts)))
        (in-topological-order? sg sorts)))
  ;; Verify that topological traversal respects topological order
  (is (let ((sg (make-example))
            sorts)
        (traverse-sorts-upwards sg
                                #'(lambda (sort)
                                    (push sort sorts)))
        (in-topological-order? sg sorts))))

;; Real-life example: integer addition

(defun integer-addition-sort-graph ()
  (sort-graph "ℕ ⊆ ℤ"
              "zero ⊆ ℕ"
              "ℕ.nz ⊆ ℕ"
              "one ⊆ ℕ.nz"
              "ℤ.nz ⊆ ℤ"
              "ℕ.nz ⊆ ℤ.nz"
              "𝔹"))

(test integer-addition-sort-graph
  (is (= (-> (integer-addition-sort-graph) sorts length)
         7))
  (is (= (-> (integer-addition-sort-graph) kinds length)
         2))
  (is (set-equal (-> (integer-addition-sort-graph) topsorts)
                 (list (sort "𝔹") (sort "ℤ"))))
  (is (set-equal (-> (integer-addition-sort-graph) (direct-subsorts (sort "ℕ")))
                 (list (sort "zero") (sort "ℕ.nz")))))
