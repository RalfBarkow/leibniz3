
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

(defun sort-name (string)
  (leibniz.names:name :sort string))

(test example
  (is (set-equal (mapcar #'sort-name '("A" "A.1" "A.1.1" "A.2"
                                       "B" "B.1" "B.2" "B.b"))
                 (mapcar #'name-of (sorts (make-example)))))
  (is (set-equal (mapcar #'sort-name '("A.1" "A.2"))
                 (mapcar #'name-of (direct-subsorts (sort (make-example) "A")))))
  (is (set-equal (mapcar #'sort-name '("A.1.1"))
                 (mapcar #'name-of (direct-subsorts (sort (make-example)"A.1")))))
  (is (set-equal (mapcar #'sort-name '("A.1" "A.1.1" "A.2"))
                 (mapcar #'name-of (subsorts (sort (make-example) "A")))))
  (is (set-equal (mapcar #'sort-name '("A" "A.1"))
                 (mapcar #'name-of (supersorts (sort (make-example) "A.1.1")))))
  (is (set-equal (mapcar #'sort-name '("A" "A.1" "A.1.1" "A.2"))
                 (mapcar #'name-of (sorts-of (kind (sort (make-example) "A"))))))
  (is (set-equal (mapcar #'sort-name '("B.1" "B.2"))
                 (mapcar #'name-of (direct-subsorts (sort (make-example) "B")))))
  (is (set-equal (mapcar #'sort-name '("B.1" "B.2" "B.b"))
                 (mapcar #'name-of (subsorts (sort (make-example) "B")))))
  (is (set-equal (mapcar #'sort-name '("B" "B.1" "B.2"))
                 (mapcar #'name-of (supersorts (sort (make-example)"B.b")))))
  (is (set-equal (mapcar #'sort-name '("A" "B"))
                 (mapcar #'name-of (topsorts (make-example)))))
  (is (set-equal (mapcar #'sort-name '("A"))
                 (mapcar #'name-of (topsorts (kind (sort (make-example) "A"))))))
  (is (set-equal (mapcar #'sort-name '("B"))
                 (mapcar #'name-of (topsorts (kind (sort (make-example) "B"))))))
  (signals cycle-in-subsort-relations
    (leibniz.sorts::add-subsort-relation (make-example)
                                         (sort-name "B")
                                         (sort-name "B.1")))
  (signals cycle-in-subsort-relations
    (leibniz.sorts::add-subsort-relation (make-example)
                                         (sort-name "B")
                                         (sort-name "B.b"))))

(defun in-topological-order? (sorts)
  (loop for s on sorts
        while (cdr s)
        when (is-subsort? (car s) (cadr s))
          return nil
        finally (return t)))

;; FiveAM doesn't like a let form inside an is form,
;; so a few tests need to be factored out as functions.
(defun subsort-depth-first-traversal-test (sg)
  (set-equal (subsorts (sort sg "B"))
             (let (subsorts*)
               (leibniz.sorts::traverse-subsorts-depth-first
                (sort sg "B")
                #'(lambda (sort) (push sort subsorts*)))
               subsorts*)))

(defun subsort-upwards-traversal-test (sg)
  (set-equal (subsorts (sort sg "B"))
             (let (subsorts*)
               (leibniz.sorts::traverse-subsorts-upwards
                (sort sg "B")
                #'(lambda (sort) (push sort subsorts*)))
               subsorts*)))

(defun subsort-upwards-traversal-topological-order-test (sg)
  (let (sorts)
    (leibniz.sorts::traverse-subsorts-upwards
     (sort sg "B")
     #'(lambda (sort)
         (push sort sorts)))
    (in-topological-order? sorts)))

(defun topological-traversal-test (sg)
  (let (sorts)
    (leibniz.sorts::traverse-sorts-upwards
     sg
     #'(lambda (sort)
         (push sort sorts)))
    (in-topological-order? sorts)))

(test traversal
  ;; Compute subsorts by depth-first traversal
  (is (subsort-depth-first-traversal-test (make-example)))
  ;; Compute subsorts by upwards traversal
  (is (subsort-upwards-traversal-test (make-example)))
  ;; ;; Verify that upwards traversal respects topological order
  (is (subsort-upwards-traversal-topological-order-test (make-example)))
  ;; ;; Verify that topological traversal respects topological order
  (is (topological-traversal-test (make-example))))

;; ;; Real-life example: integers

(defun integer-sort-graph ()
  (sort-graph "ℕ ⊆ ℤ"
              "zero ⊆ ℕ"
              "ℕ.nz ⊆ ℕ"
              "one ⊆ ℕ.nz"
              "ℤ.nz ⊆ ℤ"
              "ℕ.nz ⊆ ℤ.nz"
              "𝔹"))

(defun integer-topsort-test ()
  (let ((sg (integer-sort-graph)))
    (set-equal  (-> sg topsorts)
                (list (sort sg "𝔹") (sort sg "ℤ")))))

(defun integer-subsort-test ()
  (let ((sg (integer-sort-graph)))
    (set-equal (direct-subsorts (sort sg "ℕ"))
               (list (sort sg "zero") (sort sg "ℕ.nz")))))

(test integer-sort-graph
  (is (= (-> (integer-sort-graph) sorts length)
         7))
  (is (= (-> (integer-sort-graph) kinds length)
         2))
  (is (integer-topsort-test))
  (is (integer-subsort-test)))
