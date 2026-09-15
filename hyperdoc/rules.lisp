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

(defgeneric make-rule (signature declaration))

(defmethod make-rule (signature (declaration rule-declaration))
  (let ((vars (make-hash-table :test #'eq)))
    (loop for var in (vars-of declaration)
          do (setf (gethash (var-name-of var) vars) (list (sort-of var))))
    (make-instance 'rule
                   :signature signature
                   :label (label-of declaration)
                   :vars vars
                   :pattern (make-term signature
                                       (pattern-of declaration)
                                       vars)
                   :condition (and (condition-of declaration)
                                   (make-term signature
                                              (condition-of declaration)
                                              vars))
                   :replacement (make-term signature
                                           (replacement-of declaration)
                                           vars))))

(defmethod make-rule (signature (declaration erroneous-declaration))
  (signal (condition-of declaration)))

;;
;; Print and HTML representations for rules
;;

(defmethod print-object ((rule rule) stream)
  (print-leibniz-syntax rule stream))

(defmethod print-leibniz-syntax ((rule rule) stream)
  (when-let (label (label-of rule))
    (print-object (first label) stream)
    (when-let (index (second label))
      (write-string "[" stream)
      (print-object (second label) stream)
      (write-string "]" stream))
    (write-string ": " stream))
  (let ((vars (-> rule vars-of alexandria:hash-table-alist
                (cl:sort #'string<
                         :key #'(lambda (v) (-> v car identifier-of))))))
    (loop for var in vars
          do (print-leibniz-syntax (car var) stream)
             (write-string ":" stream)
             (loop for sort in (cdr var)
                   do (print-leibniz-syntax sort stream)
                   (write-string ", " stream))))
  (print-leibniz-syntax (pattern-of rule) stream)
  (write-string " ⇒ " stream)
  (print-leibniz-syntax (replacement-of rule) stream)
  (when-let (condition (condition-of rule))
    (write-string " | " stream)
    (print-leibniz-syntax condition stream)))

(defmethod views:html-representation ((rule rule) &optional id)
  (views:html
    (:span :class "rule" :id id
           (when-let (label (label-of rule))
             (views:html
               (:span :class "rule-label"
                      (views:html-representation (first label))
                      (views:esc (first label))
                      (when-let (index (second label))
                        (views:esc "[")
                        (views:html-representation (second label))
                        (views:esc "]"))
                      (views:esc ": "))))
           (let ((vars (-> rule vars-of alexandria:hash-table-alist
                         (cl:sort #'string<
                                  :key #'(lambda (v) (-> v car identifier-of))))))
             (loop for var in vars
                   do (views:html
                        (:span :class "var-decl"
                               (:span :class "var"
                                      (views:html-representation (car var)))
                               (views:esc ":")
                               (loop for sort in (cdr var)
                                     do (views:html
                                          (:span :class "sort"
                                                 (views:html-representation sort)))
                                        (views:esc ", "))))))
           (views:html
             (:span :class "rule-pattern"
                    (views:html-representation (pattern-of rule)))
             (views:esc " ⇒ ")
             (:span :class "rule-replacement"
                    (views:html-representation (replacement-of rule))))
           (when-let (condition (condition-of rule))
             (views:html
               (views:esc " | ")
               (:span :class "rule-condition"
                      (views:html-representation condition)))))))
