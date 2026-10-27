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

