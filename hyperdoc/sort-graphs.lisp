;;;; Sorts and sort graphs
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.sorts)

(defclass sort ()
  ((name :reader name-of :initarg :name :type noarg-op-name)))

(defmethod equal? ((a sort) (b sort))
  (eq (name-of a) (name-of b)))

(defclass kind ()
  ((elements :accessor elements-of :initarg :elements :type list)))

(defmethod equal? ((a kind) (b kind))
  (null (set-exclusive-or (elements-of a) (elements-of b)
                          :key #'name-of :test #'eq)))

(defclass sort-graph ()
  ((subsorts :reader subsorts-of :initform (make-hash-table)
             :documentation "Maps sorts to their direct subsorts.")
   (supersorts :reader supersorts-of :initform (make-hash-table)
               :documentation "Maps sorts to their direct supersorts.")
   (kinds :reader kinds-of :initform (make-hash-table)
          :documentation "Maps sorts to their kinds.")))

(defmethod equal? ((a sort-graph) (b sort-graph))
  ;; Both supersorts and kinds can be reconstructed from subsorts, so
  ;; there is no need to test them, assuming the sort graph is
  ;; correctly constructed.
  (equal? (subsorts-of a) (subsorts-of b)))

(defun has-sort? (sg sort)
  (declare (type sort-graph sg) (type sort sort))
  (nth-value 1 (gethash sort (subsorts-of sg))))

(defun assert-has-sort (sg sort)
  (declare (type sort-graph sg) (type sort sort))
  (assert (has-sort? sg sort)))

(defun add-sort (sg sort)
  (declare (type sort-graph sg) (type sort sort))
  (unless (has-sort? sg sort)
    (setf (gethash sort (subsorts-of sg))
          nil)
    (setf (gethash sort (supersorts-of sg))
          nil)
    (setf (gethash sort (kinds-of sg))
          (make-instance 'kind :elements (list sort)))))

(defun merge-kinds (a b)
  (declare (type kind a b))
  (let ((el-a (elements-of a))
        (el-b (elements-of b)))
    (make-instance 'kind :elements (union el-a el-b))))

(defun add-subsort-relation (sg sub super)
  (declare (type sort-graph sg) (type sort sub super))
  (unless (equal? sub super)
    (when (is-subsort? sg super sub)
      (error "cycle in subsort relation ~a ⊆ ~a" sub super))
    (pushnew sub (gethash super (subsorts-of sg))
             :test #'equal?)
    (pushnew super (gethash sub (supersorts-of sg))
             :test #'equal?)
    (let ((merged-kind (merge-kinds (gethash sub (kinds-of sg))
                                    (gethash super (kinds-of sg)))))
      (setf (gethash sub (kinds-of sg)) merged-kind)
      (setf (gethash super (kinds-of sg)) merged-kind))))

(defun is-subsort? (sg sub super)
  (declare (type sort-graph sg) (type sort sub super))
  (or (equal? sub super)
      (let ((ss (gethash super (subsorts-of sg))))
        (or (member sub ss)
            (loop for s in ss
                  when (is-subsort? sg sub s)
                    return t
                  finally (return nil))))))

(defun make-sort-graph (sort-declarations subsort-declarations)
  (let ((sg (make-instance 'sort-graph)))
    (loop for sort-decl in sort-declarations
          for sort = (make-instance 'sort :name (name-of sort-decl))
          do (add-sort sg sort))
    (loop for subsort-decl in subsort-declarations
          for subsort = (make-instance 'sort :name (subsort-of subsort-decl))
          for supersort = (make-instance 'sort :name (supersort-of subsort-decl))
          do (add-sort sg subsort)
             (add-sort sg supersort)
             (add-subsort-relation sg subsort supersort))
    sg))
