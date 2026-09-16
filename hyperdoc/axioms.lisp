;;;; Axioms
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.axioms)

(defclass axiom ()
  ((signature :reader signature-of :initarg :signature :type signature)
   (vars :reader vars-of :initarg :vars :initform nil :type list)
   (left-pattern :reader left-pattern-of :initarg :left-pattern :type term)
   (right-pattern :reader right-pattern-of :initarg :right-pattern :type term)
   (condition :reader condition-of :initarg :condition :type (or null term))))

(defgeneric make-axiom (signature declaration))

(defmethod make-axiom (signature (declaration axiom-declaration))
  (let ((vars (make-hash-table :test #'eq)))
    (loop for var in (vars-of declaration)
          do (setf (gethash (var-name-of var) vars) (sorts-of var)))
    (make-instance 'axiom
                   :signature signature
                   :vars vars
                   :left-pattern (make-term signature
                                            (left-pattern-of declaration)
                                            vars)
                   :right-pattern (make-term signature
                                             (right-pattern-of declaration)
                                             vars)
                   :condition (and (condition-of declaration)
                                   (make-term signature
                                              (condition-of declaration)
                                              vars)))))

(defmethod make-axiom (signature (declaration erroneous-declaration))
  (signal (condition-of declaration)))

;;
;; Print and HTML representations for axioms
;;

(defmethod print-object ((axiom axiom) stream)
  (print-leibniz-syntax axiom stream))

(defmethod print-leibniz-syntax ((axiom axiom) stream)
  (let ((vars (-> axiom vars-of alexandria:hash-table-alist
                (cl:sort #'string<
                         :key #'(lambda (v) (-> v car identifier-of))))))
    (loop for var in vars
          do (print-leibniz-syntax (car var) stream)
             (write-string ":" stream)
             (loop for sort in (cdr var)
                   do (print-leibniz-syntax sort stream)
                   (write-string ", " stream))))
  (print-leibniz-syntax (left-pattern-of axiom) stream)
  (write-string " = " stream)
  (print-leibniz-syntax (right-pattern-of axiom) stream)
  (when-let (condition (condition-of axiom))
    (write-string " | " stream)
    (print-leibniz-syntax condition stream)))

(defmethod views:html-representation ((axiom axiom) &optional id)
  (views:html
    (:span :class "axiom" :id id
           (let ((vars (-> axiom vars-of alexandria:hash-table-alist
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
             (:span :class "axiom-left-pattern"
                    (views:html-representation (left-pattern-of axiom)))
             (views:esc " = ")
             (:span :class "axiom-right-pattern"
                    (views:html-representation (right-pattern-of axiom))))
           (when-let (condition (condition-of axiom))
             (views:html
               (views:esc " | ")
               (:span :class "axiom-condition"
                      (views:html-representation condition)))))))
