;;;; Rules
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.rules)

(defclass rule ()
  ((signature :reader signature-of :initarg :signature :type signature)
   (label :reader label-of :initarg :label :type list)
   (vars :reader vars-of :initarg :vars :initform nil :type list)
   (pattern :reader pattern-of :initarg :pattern :type term)
   (condition :reader condition-of :initarg :condition :type (or null term))
   (replacement :reader replacement-of :initarg :replacement :type term)))

(defun make-rule (signature rule-declaration)
  (make-instance 'rule
                 :signature signature
                 :label (label-of rule-declaration)
                 :vars (mapcar #'(lambda (v)
                                   (make-term signature v))
                               (vars-of rule-declaration))
                 :pattern (make-term signature (pattern-of rule-declaration))
                 :condition (and (condition-of rule-declaration)
                                 (make-term signature (condition-of rule-declaration)))
                 :replacement (make-term signature (replacement-of rule-declaration))))
