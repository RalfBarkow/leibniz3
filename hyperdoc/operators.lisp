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

(defmethod print-object ((rank rank) stream)
  (format stream "(~{~a~^, ~}) → (~{~a~^, ~})"
          (arity-of rank)
          (sorts-of rank)))

(defclass op ()
  ((sort-graph :reader sort-graph-of :initarg :sort-graph :type sort-graph)
   (name :reader name-of :initarg :name :type op-name)
   (k-rank :accessor k-rank-of :initform nil :type (or null rank))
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

(defun add-rank (op args sorts)
  (declare (type op op) (type list args) (type list sorts))
  (let* ((rank (make-instance 'rank
                              :sort-graph (sort-graph-of op)
                              :arity args
                              :sorts sorts))
         (k-rank (lift-to-kinds rank)))
    (when (null (k-rank-of op))
      (setf (k-rank-of op) k-rank))
    (unless (equal? k-rank (k-rank-of op))
      (error 'rank-mismatch
             :op-k-rank (k-rank-of op)
             :added-k-rank k-rank))
    (push rank (ranks-of op)))
  op)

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

(define-condition rank-mismatch (error)
  ((op-k-rank :initarg :op-k-rank :type rank)
   (added-k-rank :initarg :added-k-rank :type rank)))

;;
;; A signature maps op names to ops
;;

(defclass signature ()
  ((sort-graph :reader sort-graph-of :initarg :sort-graph :type sort-graph)
   (ops :reader ops-of :type hash-table :initform (make-hash-table :test #'eq))))

(defun make-signature (sg op-declarations)
  (declare (type sort-graph sg) (type list op-declarations))
  (let ((signature (make-instance 'signature
                                  :sort-graph sg)))
    (loop for op-decl in op-declarations
          do (add-op signature op-decl))
    signature))

(defun add-op (signature op-decl)
  (declare (type signature signature) (type op-declaration op-decl))
  (let* ((name (name-of op-decl))
         (op (gethash name (ops-of signature))))
    (unless op
      (setf op (make-instance 'op
                              :name name
                              :sort-graph (sort-graph-of signature)))
      (setf (gethash name (ops-of signature)) op))
    (add-rank op (args-of op-decl) (sorts-of op-decl)))
  signature)
