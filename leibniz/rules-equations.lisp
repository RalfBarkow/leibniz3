;;;; Rules and equations
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.rules-equations)

;;
;; Rules
;;

(defclass rule ()
  ((context :reader context-of :initarg :context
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
  ((context :reader context-of :initarg :context :type signature)
   (symbol :reader symbol-of :initarg :symbol :type symbol)
   (var-names :reader var-names-of :initarg :var-names :type list)))

(defmethod term-declaration ((tf term-function))
  (make-instance 'function-term#
                 :symbol (symbol-of tf)
                 :var-names (var-names-of tf)))

(defgeneric make-rule (signature declaration))

(defmethod make-rule (signature (declaration rule-declaration))
  (check-signature-for-boolean signature (condition-of declaration))
  (let* ((vars (make-var-table signature declaration))
         (condition (check-condition-for-boolean signature declaration))
         (r-decl (replacement-of declaration))
         (replacement (typecase r-decl
                        (function-term#
                         (make-instance 'term-function
                                        :context signature
                                        :symbol (symbol-of r-decl)
                                        :var-names (var-names-of r-decl)))
                        (t
                         (make-term signature r-decl vars)))))
    (make-instance 'rule
                   :context signature
                   :label (label-of declaration)
                   :vars vars
                   :pattern (make-term signature
                                       (pattern-of declaration)
                                       vars)
                   :condition condition
                   :replacement replacement)))

(defun check-signature-for-boolean (signature has-condition?)
  (let ((bool-sort (sort signature "𝔹")))
    (when has-condition?
      (unless (and bool-sort
                   (equal? (handler-case
                               (lookup-sorts signature (name :noarg "⊤") nil)
                             (no-matching-operator (_)
                               (declare (ignore _))
                               nil))
                           (list bool-sort))
                   (equal? (handler-case
                               (lookup-sorts signature (name :noarg "⊥") nil)
                             (no-matching-operator (_)
                               (declare (ignore _))
                               nil))
                           (list bool-sort)))
        (error 'no-booleans-in-signature
               :context signature)))))

(defun check-condition-for-boolean (signature condition-decl)
  (let* ((vars (make-var-table signature condition-decl))
         (condition (and (condition-of condition-decl)
                         (make-term signature
                                    (condition-of condition-decl)
                                    vars))))
    (when condition
      (unless (member (sort signature "𝔹") (sorts-of condition)
                      :test #'eq)
        (error 'condition-not-boolean
               :condition condition)))
    condition))

(define-condition no-booleans-in-signature (error)
  ((context :reader context-of :initarg :context :type signature)))

(define-condition condition-not-boolean (error)
  ((condition :reader condition-of :initarg condition :type term)))

(defun make-var-table (signature declaration)
  (let ((vars (make-hash-table :test #'eq)))
    (loop for var# in (vars-of declaration)
          for sorts = (loop for sn in (sorts-of var#)
                            for sort = (sort signature sn)
                            if sort
                              collect sort
                            else
                              do (error 'undeclared-sort
                                        :context signature
                                        :sort-name sn))
          do (setf (gethash (var-name-of var#) vars) sorts))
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

(defun rule-declaration (rule)
  (make-instance 'rule-declaration
                 :label (label-of rule)
                 :vars (loop for vn being the hash-keys of (vars-of rule)
                             with (hash-values sorts)
                             collect (make-instance 'var-term#
                                                    :var-name vn
                                                    :sorts (mapcar #'name-of sorts)))
                 :pattern (term-declaration (pattern-of rule))
                 :condition (when-let (c (condition-of rule))
                              (term-declaration c))
                 :replacement (term-declaration (replacement-of rule))))

;;
;; Equations
;;

(defclass equation ()
  ((context :reader context-of :initarg :context
            :type signature)
   (label :reader label-of :initarg :label
          :type string)
   (vars :reader vars-of :initarg :vars :initform nil
         :type list)
   (left-pattern :reader left-pattern-of :initarg :left-pattern
                 :type term)
   (right-pattern :reader right-pattern-of :initarg :right-pattern
                  :type term)
   (condition :reader condition-of :initarg :condition
              :type (or null term))))

(defgeneric make-equation (signature declaration))

(defmethod make-equation (signature (declaration equation-declaration))
  (check-signature-for-boolean signature (condition-of declaration))
  (let ((vars (make-var-table signature declaration))
        (condition (check-condition-for-boolean signature declaration)))
    (make-instance 'equation
                   :context signature
                   :label (label-of declaration)
                   :vars vars
                   :left-pattern (make-term signature
                                            (left-pattern-of declaration)
                                            vars)
                   :right-pattern (make-term signature
                                             (right-pattern-of declaration)
                                             vars)
                   :condition condition)))

(defmethod make-equation (signature (declaration erroneous-declaration))
  (signal (condition-of declaration)))

(defun make-equations (signature equation-declarations)
  (let ((equations (make-array (length equation-declarations)
                               :element-type '(or equation condition)
                               :initial-element (make-condition
                                                 'unbound-variable))))
    (loop for equation-decl in equation-declarations
          for i from 0
          for equation = (handler-case
                             (make-equation signature equation-decl)
                           (error (c) c))
          do (setf (aref equations i) equation))
    equations))

(defun equation-declaration (equation)
  (make-instance 'equation-declaration
                 :label (label-of equation)
                 :vars (loop for vn being the hash-keys of (vars-of equation)
                             with (hash-values sorts)
                             collect (make-instance 'var-term#
                                                    :var-name vn
                                                    :sorts (mapcar #'name-of sorts)))
                 :left-pattern (term-declaration (left-pattern-of equation))
                 :right-pattern (term-declaration (right-pattern-of equation))
                 :condition (when-let (c (condition-of equation))
                              (term-declaration c))))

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
  (loop for var in (var-alist (vars-of rule))
        do (print-leibniz-syntax (car var) stream)
           (write-string ":" stream)
           (loop for sort in (cdr var)
                 do (print-leibniz-syntax sort stream)
                    (write-string ", " stream)))
  (print-leibniz-syntax (pattern-of rule) stream)
  (write-string " ⇒ " stream)
  (print-leibniz-syntax (replacement-of rule) stream)
  (when-let (condition (condition-of rule))
    (write-string " | " stream)
    (print-leibniz-syntax condition stream)))

(defun var-alist (var-dict)
  (-> var-dict
    alexandria:hash-table-alist
    (cl:sort #'string<
             :key #'(lambda (v) (-> v car identifier-of)))))

(defmethod print-object ((tf term-function) stream)
  (print-leibniz-syntax tf stream))

(defmethod print-leibniz-syntax ((tf term-function) stream)
  (format stream "Lisp:(~A ~{~A~^ ~})"
          (symbol-of tf)
          (var-names-of tf)))

(defmethod views:html-representation ((tf term-function) &optional id)
  (views:html
    (:span :id id
           (views:esc "Lisp:(")
           (views:html-representation (symbol-of tf))
           (loop for vn in (var-names-of tf)
                 do (views:html
                      (views:esc " ")
                      (views:html-representation vn)))
           (views:esc ")"))))

(defmethod views:html-representation ((rule rule) &optional id)
  (let ((*vars-declared* nil))
    (views:html
      (:span :class "rule" :id id
             (when-let (label (label-of rule))
               (views:html
                 (:span :class "rule-label"
                        (views:html-representation (first label))
                        (when-let (index (second label))
                          (views:esc "[")
                          (views:html-representation (second label))
                          (views:esc "]"))
                        (views:esc ":  "))))
             (:span :class "avoid-break"
                    (loop for var in (var-alist (vars-of rule))
                          do (views:html
                               (:span :class "var-decl avoid-break"
                                      (views:html-representation (car var))
                                      (views:esc ":")
                                      (loop for sort in (cdr var)
                                            do (views:html-representation sort)
                                               (views:esc ", "))))
                             (pushnew (car var) *vars-declared*)))
             (views:str " ")
             (views:html
               (:span :class "rule-pattern avoid-break"
                      (html-representation* (pattern-of rule)))
               (views:esc " ⇒ ")
               (:span :class "rule-replacement avoid-break"
                      (html-representation* (replacement-of rule))))
             (when-let (condition (condition-of rule))
               (views:html
                 (:span :class "avoid-break"
                        (views:esc " | ")
                        (:span :class "rule-condition"
                               (html-representation* condition)))))))))

;;
;; Print and HTML representations for equations
;;

(defmethod print-object ((equation equation) stream)
  (print-leibniz-syntax equation stream))

(defmethod print-leibniz-syntax ((equation equation) stream)
  (loop for var in (var-alist (vars-of equation))
        do (print-leibniz-syntax (car var) stream)
           (write-string ":" stream)
           (loop for sort in (cdr var)
                 do (print-leibniz-syntax sort stream)
                    (write-string ", " stream)))
  (print-leibniz-syntax (left-pattern-of equation) stream)
  (write-string " = " stream)
  (print-leibniz-syntax (right-pattern-of equation) stream)
  (when-let (condition (condition-of equation))
    (write-string " | " stream)
    (print-leibniz-syntax condition stream)))

(defmethod views:html-representation ((equation equation) &optional id)
  (let ((*vars-declared* nil))
    (views:html
      (:span :class "equation" :id id
             (when-let (label (label-of equation))
               (views:html
                 (:span :class "equation-label"
                        (views:html-representation label)
                        (views:esc ": "))))
             (:span :class "avoid-break"
                    (loop for var in (var-alist (vars-of equation))
                          do (views:html
                               (:span :class "var-decl avoid-break"
                                      (views:html-representation (car var))
                                      (views:esc ":")
                                      (loop for sort in (cdr var)
                                            do (views:html-representation sort)
                                               (views:esc ", "))))
                             (pushnew (car var) *vars-declared*)))
             (views:str " ")
             (views:html
               (:span :class "equation-left-pattern avoid-break"
                      (html-representation* (left-pattern-of equation)))
               (views:esc " = ")
               (:span :class "equation-right-pattern avoid-break"
                      (html-representation* (right-pattern-of equation))))
             (when-let (condition (condition-of equation))
               (views:html
                 (:span :class "avoid-break"
                        (views:esc " | ")
                        (:span :class "equation-condition"
                               (html-representation* condition)))))))))

;;
;; Views
;;

(views:defview 👀parts (rule rule)
  (views:html-view :title "Parts" :priority 1
    (when-let (label (label-of rule))
      (views:html
        (:span :class "rule-label"
               (views:html-representation (first label))
               (when-let (index (second label))
                 (views:esc "[")
                 (views:html-representation index)
                 (views:esc "]"))
               (views:esc ": "))
        (:br)))
    (loop for var in (var-alist (vars-of rule))
          do (views:html
               (:span :class "var-decl"
                      (views:html-representation (car var))
                      (views:esc ":")
                      (loop for sort in (cdr var)
                            do (views:object-ref sort)
                               (views:esc ", ")))))
    (unless (zerop (hash-table-count (vars-of rule)))
      (views:html (:br)))
    (views:html
      (:span :class "rule-pattern"
             (views:object-ref (pattern-of rule)))
      (:br)
      (views:esc " ⇒ ")
      (:br)
      (:span :class "rule-replacement"
             (views:object-ref (replacement-of rule))))
    (when-let (condition (condition-of rule))
      (views:html
        (:br)
        (views:esc " | ")
        (:span :class "rule-condition"
               (views:object-ref condition))))))

(views:defview 👀parts (equation equation)
  (views:html-view :title "Parts" :priority 1
    (when-let (label (label-of equation))
      (views:html
        (:span :class "equation-label"
               (views:html-representation label)
               (views:esc ": "))
        (:br)))
    (loop for var in (var-alist (vars-of equation))
          do (views:html
               (:span :class "var-decl"
                      (views:html-representation (car var))
                      (views:esc ":")
                      (loop for sort in (cdr var)
                            do (views:object-ref sort)
                               (views:esc ", ")))))
    (unless (zerop (hash-table-count (vars-of equation)))
      (views:html (:br)))
    (views:html
      (:span :class "equation-left-pattern"
             (views:object-ref (left-pattern-of equation)))
      (:br)
      (views:esc " = ")
      (:br)
      (:span :class "equation-right-pattern"
             (views:object-ref (right-pattern-of equation))))
    (when-let (condition (condition-of equation))
      (views:html
        (:br)
        (views:esc " | ")
        (:span :class "equation-condition"
               (views:object-ref condition))))))
