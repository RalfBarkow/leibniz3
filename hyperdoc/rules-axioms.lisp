;;;; Rules and axioms
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.rules-axioms)

;;
;; Rules
;;

(defclass rule ()
  ((signature :reader signature-of :initarg :signature
              :type signature)
   (label :reader label-of :initarg :label
          :type list)
   (vars :reader vars-of :initarg :vars :initform nil
         :type list)
   (pattern :reader pattern-of :initarg :pattern
            :type term)
   (condition :reader condition-of :initarg :condition
              :type (or null term))
   (replacement :reader replacement-of :initarg :replacement
                :type (or term term-function))))

(defclass term-function ()
  ((symbol :reader symbol-of :initarg :symbol :type symbol)
   (var-names :reader var-names-of :initarg :var-names :type list)))

(defgeneric make-rule (signature declaration))

(defmethod make-rule (signature (declaration rule-declaration))
  (check-signature-for-boolean signature (condition-of declaration))
  (let* ((vars (make-var-table declaration))
         (condition (check-condition-for-boolean signature declaration))
         (r-decl (replacement-of declaration))
         (replacement (typecase r-decl
                        (function-term%
                         (make-instance 'term-function
                                        :symbol (symbol-of r-decl)
                                        :var-names (var-names-of r-decl)))
                        (t
                         (make-term signature r-decl vars)))))
    (make-instance 'rule
                   :signature signature
                   :label (label-of declaration)
                   :vars vars
                   :pattern (make-term signature
                                       (pattern-of declaration)
                                       vars)
                   :condition condition
                   :replacement replacement)))

(defun check-signature-for-boolean (signature has-condition?)
  (when has-condition?
    (unless (and (equal? (handler-case
                             (lookup-sorts signature (name :noarg "⊤") nil)
                           (no-matching-operator (_)
                             (declare (ignore _))
                             nil))
                         (list (name :sort "𝔹")))
                 (equal? (handler-case
                             (lookup-sorts signature (name :noarg "⊥") nil)
                           (no-matching-operator (_)
                             (declare (ignore _))
                             nil))
                         (list (name :sort "𝔹"))))
      (error 'no-booleans-in-signature
             :signature signature))))

(defun check-condition-for-boolean (signature condition-decl)
  (let* ((vars (make-var-table condition-decl))
         (condition (and (condition-of condition-decl)
                         (make-term signature
                                    (condition-of condition-decl)
                                    vars))))
    (when condition
      (unless (member (name :sort "𝔹") (sorts-of condition)
                      :test #'eq)
        (error 'condition-not-boolean
               :condition condition)))
    condition))

(define-condition no-booleans-in-signature (error)
  ((signature :reader signature-of :initarg :signature :type signature)))

(define-condition condition-not-boolean (error)
  ((condition :reader condition-of :initarg condition :type term)))

(defun make-var-table (declaration)
  (let ((vars (make-hash-table :test #'eq)))
    (loop for var in (vars-of declaration)
          do (setf (gethash (var-name-of var) vars) (sorts-of var)))
    vars))

(defmethod make-rule (signature (declaration erroneous-declaration))
  (signal (condition-of declaration)))

(defun make-rules (signature rule-declarations)
  (let ((rules (make-array (length rule-declarations)
                           :element-type '(or rule condition)
                           :initial-element (make-condition 'unbound-variable))))
    (loop for rule-decl in rule-declarations
          for i from 0
          for rule = (handler-case
                         (make-rule signature rule-decl)
                       (error (c) c))
          do (setf (aref rules i) rule))
    rules))

(defun match-rule (rule term)
  (match-term (-> rule signature-of sort-graph-of)
              (-> rule pattern-of)
              term))

(defun match-rule-and-check-condition (rule term)
  (if-let (bindings (match-rule rule term))
    (if-let (condition (condition-of rule))
      (let ((c (leibniz.rewriting:reduce-term (substitute-vars (signature-of rule)
                                                               condition
                                                               bindings))))
        (values bindings (equal? c (leibniz.truth:term-true))))
      (values bindings t))
    (values nil nil)))

(defun apply-rule (rule term)
  (multiple-value-bind (bindings condition?)
      (match-rule-and-check-condition rule term)
    (cond
     ;; Term doesn't match.
     ((not bindings) (values term nil))
     ;; Condition doesn't reduce to "true".
     ((not condition?) (values term nil))
     ;; Rule defined by a Lisp function.
     ((typep (replacement-of rule) 'term-function)
      (if-let (result (apply-function (signature-of rule) (replacement-of rule) bindings))
        (values result t)
        (values  term nil)))
     ;; Standard rule with replacement pattern.
     (t (values (substitute-vars (signature-of rule) (replacement-of rule) bindings)
                t)))))

(defun apply-function (signature fn bindings)
  (let ((args (mapcar #'(lambda (vn)
                          (let ((term (gethash vn bindings)))
                            (and term
                                 (typep term 'literal-term)
                                 (value-of term))))
                      (var-names-of fn))))
    ;; Apply function only if all args are literal terms.
    (when (every #'identity args)
      (make-return-value signature
                         (apply (symbol-of fn) args)))))

(defun make-return-value (signature fn-return-value)
  (case fn-return-value
    ((nil) (leibniz.truth:term-false))
    ((t) (leibniz.truth:term-true))
    (otherwise (make-literal-term signature fn-return-value))))

;;
;; Axioms
;;

(defclass axiom ()
  ((signature :reader signature-of :initarg :signature
              :type signature)
   (vars :reader vars-of :initarg :vars :initform nil
         :type list)
   (left-pattern :reader left-pattern-of :initarg :left-pattern
                 :type term)
   (right-pattern :reader right-pattern-of :initarg :right-pattern
                  :type term)
   (condition :reader condition-of :initarg :condition
              :type (or null term))))

(defgeneric make-axiom (signature declaration))

(defmethod make-axiom (signature (declaration axiom-declaration))
  (check-signature-for-boolean signature (condition-of declaration))
  (let ((vars (make-var-table declaration))
        (condition (check-condition-for-boolean signature declaration)))
    (make-instance 'axiom
                   :signature signature
                   :vars vars
                   :left-pattern (make-term signature
                                            (left-pattern-of declaration)
                                            vars)
                   :right-pattern (make-term signature
                                             (right-pattern-of declaration)
                                             vars)
                   :condition condition)))

(defmethod make-axiom (signature (declaration erroneous-declaration))
  (signal (condition-of declaration)))

(defun make-axioms (signature axiom-declarations)
  (let ((axioms (make-array (length axiom-declarations)
                            :element-type '(or axiom condition)
                            :initial-element (make-condition 'unbound-variable))))
    (loop for axiom-decl in axiom-declarations
          for i from 0
          for axiom = (handler-case
                          (make-axiom signature axiom-decl)
                        (error (c) c))
          do (setf (aref axioms i) axiom))
    axioms))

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
