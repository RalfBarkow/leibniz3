;;;; Operators and signatures
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.operators)

(defclass rank ()
  ((sort-graph :reader sort-graph-of :initarg :sort-graph :type sort-graph)
   (arity :reader arity-of :initarg :arity :type list)
   (sorts :reader sorts-of :initarg :sorts :type list)))

(defmethod equal? ((a rank) (b rank))
  (and (eq (sort-graph-of a) (sort-graph-of b))
       (equal? (arity-of a) (arity-of b))
       (equal? (sorts-of a) (sorts-of b))))

(defun rank<= (a b)
  (declare (type rank a b))
  (let ((sg (sort-graph-of a)))
    (assert (eq sg (sort-graph-of b)))
    (assert (= (length (arity-of a)) (length (arity-of b))))
    (assert (= (length (sorts-of a)) (length (sorts-of b))))
    (let ((arity< (loop for aa on (arity-of a)
                        for ab on (arity-of b)
                        unless (is-subsort? sg (car aa) (car ab))
                          return nil
                        finally (return t)))
          (sorts< (loop for sa on (sorts-of a)
                        for sb on (sorts-of b)
                        unless (is-subsort? sg (car sa) (car sb))
                          return nil
                        finally (return t))))
      (values (and arity< sorts<) arity< sorts<))))

(defmethod print-object ((rank rank) stream)
  (format stream "(~{~a~^, ~}) → (~{~a~^, ~})"
          (arity-of rank)
          (sorts-of rank)))

(defclass op ()
  ((sort-graph :reader sort-graph-of :initarg :sort-graph :type sort-graph)
   (name :reader name-of :initarg :name :type op-name)
   (k-rank :accessor k-rank-of :initarg :k-rank :type rank)
   (ranks :accessor ranks-of :initform nil :type list)))

(defmethod print-object ((op op) stream)
  (print-leibniz-syntax op stream))

(defmethod print-leibniz-syntax ((op op) stream)
  (loop for item in (syntax-items (name-of op) (-> op k-rank-of arity-of))
        do (print-leibniz-syntax item stream))
  (write-string " : " stream)
  (loop for item in (insert-commas (-> op k-rank-of sorts-of))
        do (print-leibniz-syntax item stream)))

(defmethod op-name ((kind kind))
  (declare (ignore kind))
  nil)

(defun add-rank (op rank)
  (declare (type op op) (type rank rank))
  (multiple-value-bind (insert? before after)
      (find-rank-position op rank)
    (when insert?
      (setf (ranks-of op)
            (append (reverse before) (list rank) after))))
  op)

(defun find-rank-position (op new-rank)
  (let ((insert? t)
        (before nil)
        (after (ranks-of op)))
    (loop for rank in (ranks-of op)
          if (equal? rank new-rank)
            ;; the same rank is already present.
            do (setf insert? nil)
               (return)
          else do
            (let (rank-test arity-test sorts-test)
              ;; compare new to current, arity and sorts.
              ;; rank-test is (and arity-test sorts-test)
              (setf (values rank-test arity-test sorts-test) (rank<= new-rank rank))
              (when rank-test
                ;; we hit a higher rank, so we must insert the new
                ;; one before it.
                (return))
              (when (and arity-test (not sorts-test))
                ;; we hit a higher arity, but the sorts are not aligned,
                ;; so this is a monotonicity error.
                (error 'operator-not-monotonic
                       :added-rank new-rank
                       :conflicting-rank rank
                       :arity-test arity-test
                       :sorts-test sorts-test
                       :lower-or-unrelated-ranks (reverse before)))
              ;; compare current to new, arity and sorts.
              (setf (values rank-test arity-test sorts-test) (rank<= rank new-rank))
              (when (and arity-test (not sorts-test))
                ;; we found a lower arity, but the sorts are not aligned,
                ;; so this is another monotonicity error.
                (error 'operator-not-monotonic
                       :added-rank new-rank
                       :conflicting-rank rank
                       :arity-test arity-test
                       :sorts-test sorts-test
                       :lower-or-unrelated-ranks (reverse before)))
              ;; the loop continues in two cases:
              ;; 1) the new arity is unrelated to the current one.
              ;; 2) the new arity is higher than the current one
              ;;    and monotonicity has been verified.
              (setf before (cons rank before))
              (setf after (cdr after))))
    (values insert? before after)))

(define-condition operator-not-monotonic (error)
  ((added-rank :initarg :added-rank :type rank)
   (conflicting-rank :initarg :conflicting-rank :type rank)
   (arity-test :initarg :arity-test :type boolean) 
   (sorts-test :initarg :sorts-test :type boolean)
   (lower-or-unrelated-ranks :initarg :lower-or-unrelated-ranks :type list)))

(defun lift-to-kinds (rank)
  (let ((sg (sort-graph-of rank)))
    (flet ((k (s) (kind sg s)))
      (let ((k-rank
             (make-instance 'rank
                            :sort-graph sg
                            :arity (mapcar #'k (arity-of rank))
                            :sorts (mapcar #'k (sorts-of rank)))))
        (when (< (-> k-rank sorts-of remove-duplicates length)
                 (-> k-rank sorts-of length))
          (error 'sorts-in-same-kind
                 :sorts (sorts-of rank)
                 :kinds (sorts-of k-rank)))
        k-rank))))

(define-condition sorts-in-same-kind (error)
  ((sorts :reader sorts-of :initarg sorts :type list)
   (kinds :reader kinds-of :initarg kinds :type list)))

;;
;; A signature maps op names/arities to ops.
;;

(defclass signature ()
  ((sort-graph :reader sort-graph-of :initarg :sort-graph :type sort-graph)
   (ops :reader ops-of :type hash-table :initform (make-hash-table :test #'equal))))

(defun make-signature (sg &optional op-declarations)
  (declare (type sort-graph sg) (type list op-declarations))
  (let ((signature (make-instance 'signature
                                  :sort-graph sg)))
    (loop for op-decl in op-declarations
          do (add-op signature op-decl))
    signature))

(defun add-op (signature op-decl)
  (declare (type signature signature) (type op-declaration op-decl))
  (let* ((name (name-of op-decl))
         (sg (sort-graph-of signature))
         (rank (make-instance 'rank
                              :sort-graph sg
                              :arity (args-of op-decl)
                              :sorts (sorts-of op-decl)))
         (k-rank (lift-to-kinds rank))
         (key (list name
                    (-> k-rank arity-of)))
         (op (or (gethash key (ops-of signature))
                 (setf (gethash key (ops-of signature))
                       (make-instance 'op
                                      :name name
                                      :sort-graph sg
                                      :k-rank k-rank)))))
    (unless (equal? k-rank (k-rank-of op))
      (error 'value-kind-mismatch
             :current-kinds (-> op k-rank-of sorts-of)
             :kinds-of-added-rank (-> k-rank sorts-of)))
    (add-rank op rank))
  signature)

(defun ops (signature)
  (-> signature ops-of alexandria:hash-table-values))

(define-condition value-kind-mismatch (error)
  ((current-kinds :initarg :current-kinds :type list)
   (kinds-of-added-rank :initarg :kinds-of-added-rank :type list)))

;;
;; Views on ops
;;

(defun rank-adjacency-matrix (ranks)
  (let* ((n (length ranks))
         (m (make-array (list n n) :element-type 'fixnum :initial-element 0)))
    (loop for i below n
          for ri in ranks
          do (loop for j below n
                   for rj in ranks
                   when (and (not (= i j))
                             (rank<= ri rj))
                     do (setf (aref m i j) 1)))
    m))

(defun minimal-adjacency-matrix (m)
  (declare (type (array fixnum 2) m))
  (let ((m-power m)
        (n (first (array-dimensions m))))
    (loop repeat (- n 2)
          do (setf m-power (m-mul m-power m))
             (apply-mask m m-power))
    m))

(defun m-mul (m1 m2)
  (declare (type (array fixnum 2) m1 m2))
  (let* ((n (array-dimension m1 0))
         (m (make-array (list n n) :element-type (array-element-type m1))))
    (loop for i below n
          do (loop for j below n
                   do (setf (aref m i j)
                            (loop for k below n
                                  sum (* (aref m1 i k)
                                         (aref m2 k j))))))
    m))

(defun apply-mask (m mask)
  (declare (type (array fixnum 2) m mask))
  (let ((n (array-dimension m 0)))
    (loop for i below n
          do (loop for j below n
                   when (> (aref mask i j) 0)
                     do (setf (aref m i j) 0)))))

(views:defview 👀op-graph (op op)
  (views:graphviz-view (views:thunk (dot-graph (ranks-of op)))
                       :engine "dot"
                       :title "Graph"
                       :priority 1))

(defun dot-graph (ranks)
  (let* ((nodes ranks)
         (n (length nodes))
         (adj-m (-> ranks rank-adjacency-matrix minimal-adjacency-matrix))
         (edges (loop for i below n
                      for ri in ranks
                      append (loop for j below n
                                   for rj in ranks
                                   when (= 1 (aref adj-m i j))
                                     collect (cons ri rj))))
         (ids (html-id-table nodes)))
    (flet ((node (n)
             `(,(gethash n ids)
               (:label ,(princ-to-string n))
               (:shape :box)))
           (edge (e)
             `(:-> ()
                ,(gethash (car e) ids)
                ,(gethash (cdr e) ids))))
      `(:digraph nil
                 (= :rankdir "BT")
                 ,@(mapcar #'node nodes)
                 ,@(mapcar #'edge edges)))))

(defun html-id-table (nodes)
  (let ((ids (make-hash-table :test #'eq)))
    (loop for node in nodes
          do (setf (gethash node ids)
                   (views:inspect-id node)))
    ids))
