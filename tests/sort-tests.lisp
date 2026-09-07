;;;; Sort graph tests
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(defpackage leibniz.sorts.tests
  (:use #:cl
        #:leibniz.infrastructure
        #:leibniz.declarations
        #:leibniz.sorts
        #:leibniz.parser
        #:fiveam)
  (:shadowing-import-from #:fiveam #:!)
  (:shadowing-import-from #:leibniz.sorts #:sort)
  (:import-from #:arrow-macros
                #:-> #:-<> #:->> #:-<>> #:<> #:some-> #:some->>)
  (:import-from #:serapeum #:dict))

(in-package :leibniz.sorts.tests)

(def-suite sort-graphs :in leibniz.tests:all-tests)

(in-suite sort-graphs)

(defun s (string)
  (leibniz.names:name :sort string))

(defun set-equal (a b)
  (null (set-exclusive-or a b)))

(defun make-example ()
  (-> (make-instance 'sort-graph)
    (add-sort (s "A"))
    (add-subsort-relation (s "A.1") (s "A"))
    (add-subsort-relation (s "A.1.1") (s "A.1"))
    (add-subsort-relation (s "A.2") (s "A"))
    (add-sort (s "B"))
    (add-subsort-relation (s "B.1") (s "B"))
    (add-subsort-relation (s "B.2") (s "B"))
    (add-subsort-relation (s "B.b") (s "B.1"))
    (add-subsort-relation (s "B.b") (s "B.2"))))

(test example
  (is (set-equal (mapcar #'s '("A" "A.1" "A.1.1" "A.2"
                               "B" "B.1" "B.2" "B.b"))
                 (sorts (make-example))))
  (is (set-equal (mapcar #'s '("A.1" "A.2"))
                 (direct-subsorts (make-example) (s "A"))))
  (is (set-equal (mapcar #'s '("A.1.1"))
                 (direct-subsorts (make-example) (s "A.1"))))
  (is (set-equal (mapcar #'s '("A.1" "A.1.1" "A.2"))
                 (subsorts (make-example) (s "A"))))
  (is (set-equal (mapcar #'s '("A" "A.1"))
                 (supersorts (make-example) (s "A.1.1"))))
  (is (set-equal (mapcar #'s '("A" "A.1" "A.1.1" "A.2"))
                 (elements-of (kind (make-example) (s "A")))))
  (is (set-equal (mapcar #'s '("B.1" "B.2"))
                 (direct-subsorts (make-example) (s "B"))))
  (is (set-equal (mapcar #'s '("B.1" "B.2" "B.b"))
                 (subsorts (make-example) (s "B"))))
  (is (set-equal (mapcar #'s '("B" "B.1" "B.2"))
                 (supersorts (make-example) (s "B.b"))))
  (is (set-equal (mapcar #'s '("A" "B"))
                 (topsorts (make-example))))
  (is (set-equal (mapcar #'s '("A"))
                 (let ((sg (make-example)))
                   (topsorts sg (kind sg (s "A"))))))
  (is (set-equal (mapcar #'s '("B"))
                 (let ((sg (make-example)))
                   (topsorts sg (kind sg (s "B"))))))
  (signals cycle-in-subsort-relations
    (add-subsort-relation (make-example) (s "B") (s "B.1")))
  (signals cycle-in-subsort-relations
    (add-subsort-relation (make-example) (s "B") (s "B.b"))))

(defun in-topological-order? (sg sorts)
  (loop for s on sorts
        while (cdr s)
        when (is-subsort? sg (car s) (cadr s))
          return nil
        finally (return t)))

(test traversal
  ;; Compute subsorts by depth-first traversal
  (is (set-equal (subsorts (make-example) (s "B"))
                 (let (subsorts*)
                   (traverse-subsorts-depth-first (make-example) (s "B")
                                                  #'(lambda (sort) (push sort subsorts*)))
                   subsorts*)))
  ;; Compute subsorts by upwards traversal
  (is (set-equal (subsorts (make-example) (s "B"))
                 (let (subsorts*)
                   (traverse-subsorts-upwards (make-example) (s "B")
                                              #'(lambda (sort) (push sort subsorts*)))
                   subsorts*)))
  ;; Verify that upwards traversal respects topological order
  (is (let ((sg (make-example))
            sorts)
        (traverse-subsorts-upwards sg (s "B")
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

(defun add-sort* (sg decl)
  (declare (type sort-graph sg) (type string decl))
  (let ((sort (name-of (parse-sort-declaration decl))))
    (add-sort sg sort)))

(defun add-subsort-relation* (sg decl)
  (declare (type sort-graph sg) (type string decl))
  (let* ((d (parse-subsort-declaration decl))
         (sub (-> d subsort-of))
         (super (-> d supersort-of)))
    (add-subsort-relation sg sub super)))

(defun integer-addition-sort-graph ()
  (-> (make-instance 'sort-graph)
    (add-subsort-relation* "ℕ ⊆ ℤ")
    (add-subsort-relation* "zero ⊆ ℕ")
    (add-subsort-relation* "ℕ.nz ⊆ ℕ")
    (add-subsort-relation* "one ⊆ ℕ.nz")
    (add-subsort-relation* "ℤ.nz ⊆ ℤ")
    (add-subsort-relation* "ℕ.nz ⊆ ℤ.nz")
    (add-sort* "𝔹")))

(test integer-addition-sort-graph
  (is (= (-> (integer-addition-sort-graph) sorts length)
         7))
  (is (= (-> (integer-addition-sort-graph) kinds length)
         2))
  (is (set-equal (-> (integer-addition-sort-graph) topsorts)
                 (list (s "𝔹") (s "ℤ"))))
  (is (set-equal (-> (integer-addition-sort-graph) (direct-subsorts (s "ℕ")))
                 (list (s "zero") (s "ℕ.nz")))))
