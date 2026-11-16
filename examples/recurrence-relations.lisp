;;;; Solver for recurrence relations
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(defpackage #:leibniz.examples.recurrence-relations
  (:use #:cl
        #:leibniz
        #:leibniz.infrastructure)
  (:local-nicknames (#:td #:tabular-data)
                    (#:views #:html-inspector-views))
  (:import-from #:leibniz.dsl
                #:context #:rules #:term)
  (:import-from #:arrow-macros
                #:->)
  (:import-from #:alexandria
                #:if-let)
  (:import-from #:serapeum
                #:dict)
  (:export #:make-recurrence-relations
           #:solve-recurrence-relations
           #:👀code))

(in-package #:leibniz.examples.recurrence-relations)

(defclass recurrence-relations ()
  ((context :reader context-of :initarg :context :type context)
   (relations :reader relations-of :initarg :relations :type list)
   (variables :reader variables-of :initarg :variables :type vector)
   (step-index :reader step-index-of :initarg :step-index
               :type leibniz.terms:var-term)
   (rhs-code :reader rhs-code-of :initarg :rhs-code :type list)
   (rhs-fns :reader rhs-fns-of :initarg :rhs-fns :type list)
   (order :reader order-of :initarg :order :type integer)))

(defun make-recurrence-relations (&key context relations substitutions (order 1))
  (let* ((rr-context (context context (rules substitutions)))
         (relations (mapcar #'(lambda (label)
                                (labeled-rule rr-context label))
                            relations))
         (lhs (mapcar #'check-and-extract-variables
                      relations))
         (variables (mapcar #'first lhs))
         (step-index (second (first lhs)))
         (code (loop for r in relations
                     collect (compile-rhs (leibniz.rewriting:reduce-term
                                           (replacement-of r))
                                          variables
                                          step-index))))
    (assert (typep step-index 'leibniz.terms:var-term))
    (assert (every #'(lambda (vs)
                       (equal? step-index (second vs)))
                   lhs))
    (make-instance 'recurrence-relations
                   :context rr-context
                   :relations relations
                   :variables variables
                   :step-index step-index
                   :rhs-code code
                   :rhs-fns (mapcar #'eval code)
                   :order order)))

(defun check-and-extract-variables (relation)
  (let ((pattern (pattern-of relation)))
    (assert (eq (op-name-of pattern)
                (leibniz.names:name :bracket)))
    (-> pattern args-of)))

(defun compile-rhs (term variables step-index)
  (let* ((var-symbols (loop for i below (length variables)
                            collect (intern (format nil "V~d" i))))
         (term-map (list* (cons step-index `step-index)
                          (loop for v in variables
                                for vs in var-symbols
                                collect (cons v vs))))
         (let-vars (loop for vs in var-symbols
                         for i from 0
                         collect (list vs `(aref columns ,i)))))
    `(lambda (columns step-index)
       (declare (type (vector (vector double-float)) columns)
                (type integer step-index))
       (let ,let-vars
         (declare (type (vector double-float) ,@var-symbols)
                  (ignorable ,@var-symbols))
         ,(compile-term term term-map)))))

(defun compile-term (term term-map)
  (if-let (code (assoc term term-map :test #'equal?))
    (cdr code)
    (typecase term
      (leibniz.terms:literal-term (value-of term))
      (leibniz.terms:var-term (error 'illegal-term :term term))
      (leibniz.terms:op-term (compile-op-term
                              (op-name-of term)
                              (args-of term)
                              term-map)))))

(defun compile-op-term (op-name args term-map)
  (let ((unary (gethash op-name
                        (dict #'eq
                              (leibniz.names:name :prefix "-") '-)))
        (binary (gethash op-name
                         (dict #'eq
                               (leibniz.names:name :infix "+") '+
                               (leibniz.names:name :infix "-") '-
                               (leibniz.names:name :infix "×") '*
                               (leibniz.names:name :infix "÷") '/
                               (leibniz.names:name :superscript) 'expt
                               (leibniz.names:name :bracket) 'aref))))
    (cond
      (unary
       (assert (= 1 (length args)))
       `(,unary ,(compile-term (first args) term-map)))
      (binary
       (assert (= 2 (length args)))
       `(,binary ,(compile-term (first args) term-map)
                 ,(compile-term (second args) term-map))))))

(define-condition illegal-term (error)
  ((term :reader term-of :initarg :term :type leibniz.terms:term)))

(defun solve-recurrence-relations (rr nsteps)
  (let* ((vars (variables-of rr))
         (df (td:make-data-frame
                 (mapcar #'leibniz-syntax vars)
                 (loop repeat (length vars)
                       collect (make-array (list nsteps)
                                           :element-type 'double-float))
                 :types (loop repeat (length vars)
                              collect 'double-float)
                 :metadata (dict :recurrence-relations rr
                                 :nsteps nsteps)))
         (columns (make-array (list (length vars))
                              :initial-contents
                              (loop for var in vars
                                    collect (td:column df (leibniz-syntax var))))))
    (declare (type (vector (vector double-float)) columns))
    ;; Assign initial values
    (loop for step from 0 below (order-of rr)
          do (loop for column across columns
                   for var in vars
                   do (setf (aref column step)
                            (coerce
                             (value-of
                              (leibniz.rewriting:reduce-term
                               (leibniz.terms:make-op-term
                                (context-of var)
                                (leibniz.names:name :bracket)
                                (list var (leibniz.terms:make-literal-term
                                           (context-of var)
                                           step)))))
                             'double-float))))
    ;; Compute the steps
    (loop for step from (order-of rr) below nsteps
          do (loop for column across columns
                   for fn in (rhs-fns-of rr)
                   do (setf (aref column step)
                            (funcall fn columns step))))
    df))

(views:defview 👀code (rr recurrence-relations)
  (views:html-view :title "Code" :priority 1
    (loop for relation in (relations-of rr)
          for code in (rhs-code-of rr)
          do (views:html
               (:div (views:html-representation relation)
                     (:br)
                     (:pre
                      (views:esc (princ-to-string code))))
               (:br)))))
