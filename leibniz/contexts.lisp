;;;; Contexts
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.contexts)

;;
;; Contexts are the basic unit of code. They include a signature
;; and add rules and equations.
;;

(defclass context (signature)
  ((rules :reader rules-of :initarg :rules :type (array rule 1))
   (equations :reader equations-of :initarg :equations :type (array equation 1))))

(defmethod print-object ((context context) stream)
  (format stream "#<context ~{~a~^ ~} ~{~a~^ ~}>"
          (kinds context)
          (mapcar #'name-of (ops context))))

(defun extend-to-context (signature
                          &optional rule-declarations equation-declarations)
  (declare (type signature signature)
           (type list rule-declarations
                      equation-declarations))
  (change-class signature 'context
                :rules (make-rules signature rule-declarations)
                :equations (make-equations signature equation-declarations)))

(defun add-rules (context rule-declarations)
  (setf (slot-value context 'rules)
        (concatenate 'vector
                     (rules-of context)
                     (make-rules context rule-declarations))))

(defun add-equations (context equation-declarations)
  (setf (slot-value context 'equations)
        (concatenate 'vector
                     (equations-of context)
                     (make-equations context equation-declarations))))

(defun make-context (cdecls)
  (let ((context (make-sort-graph (sorts-of cdecls) (subsorts-of cdecls))))
    (extend-to-signature context (ops-of cdecls) (builtins-of cdecls))
    (extend-to-context context (rules-of cdecls) (equations-of cdecls))
    context))

(defun copy-context (context)
  (let ((new (copy-signature context)))
    (extend-to-context new
                       (loop for rule across (rules-of context)
                             collect (rule-declaration rule))
                       (loop for equation across (equations-of context)
                             collect (equation-declaration equation)))
    new))

;;
;; Retrieve labeled rules and equations
;;

(defun labeled-rule (context label &optional index)
  (loop for rule across (rules-of context)
        when (equal (label-of rule) (list label index))
          return rule
        finally (return nil)))

;;
;; Views
;;

(views:defview 👀rules (c context)
  (when-let (rules (rules-of c))
    (-> rules
      views:👀items
      (views:rename :title "Rules" :priority 4))))

(views:defview 👀equations (c context)
  (when-let (equations (equations-of c))
    (-> equations
      views:👀items
      (views:rename :title "Equations" :priority 5))))

