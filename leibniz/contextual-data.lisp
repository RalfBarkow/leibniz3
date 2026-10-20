;;;; Leibniz data with attached contexts
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.contexts)

;;
;; Terms, sorts, rules, and equations do not refer to contexts,
;; and in fact are used in context definitions. However, in
;; the practical use of Leibniz, they usually need to be
;; accompanied by a context for inspection (e.g. sorts shown
;; with their place in the sort graph) or manipulation (e.g.
;; terms presented alongside their full reduction).
;;
;; The classes defined in the following wrap Leibniz data
;; with a context. Most Leibniz client code should use
;; these classes rather than the raw ones.
;;

;; Terms

(defclass term-in-context ()
  ((term :reader term-of :initarg :term :type term)
   (context :reader context-of :initarg :context :type context)))

(defmethod sorts-of ((term term-in-context))
  (lift-sorts (-> term term-of sorts-of) (-> term context-of)))

(defun lift-sorts (sorts context)
  (loop for sort in sorts
        collect (make-instance 'sort-in-context
                               :sort sort
                               :context context)))

(defmethod args-of ((term term-in-context))
  (loop for arg in (-> term term-of args-of)
        collect (make-instance 'term-in-context
                               :term arg
                               :context (-> term context-of))))

(defmethod print-object ((term term-in-context) stream)
  (print-object (term-of term) stream))

(defmethod views:html-representation ((term term-in-context) &optional id)
  (views:html-representation (term-of term) id))

(views:defview 👀term (t-i-c term-in-context)
  (views:html-view :title "Term" :priority 1
    (views:html
      (:table (term-with-children (term-of t-i-c) t-i-c 0)))))

(defgeneric term-with-children (term context indent))

(defmethod term-with-children ((term term) t-i-c indent)
  (row-for-term term t-i-c indent))

(defmethod term-with-children ((term op-term) t-i-c indent)
  (row-for-term term t-i-c indent)
  (when-let (args (args-of term))
    (views:html
      (:tr
       (:td)
       (:td (:span :style (format nil "margin-left: ~dem;" (* 2 (1+ indent)))
                   (views:object-ref (op-name-of term)))))
      (loop for arg in args
            do (term-with-children arg
                                   (make-instance 'term-in-context
                                                  :term arg
                                                  :context (context-of t-i-c))
                                   (1+ indent))))))

(defun row-for-term (term t-i-c indent)
  (views:html
    (:tr
     (:td (loop for sort in (sorts-of t-i-c)
                do (views:object-ref sort)))
     (:td (:span :style (format nil "margin-left: ~dem;" (1+ (* 2 indent)))
                 (views:object-ref t-i-c))))))

;; Sorts

(defclass sort-in-context ()
  ((sort :reader sort-of :initarg :sort :type sort-name)
   (context :reader context-of :initarg :context :type context)))

(defmethod print-object ((sort sort-in-context) stream)
  (print-object (sort-of sort) stream))

(defmethod views:html-representation ((sort sort-in-context) &optional id)
  (views:html-representation (sort-of sort) id))

(views:defview 👀sort-graph (sort sort-in-context)
  (👀sort-graph (make-instance 'sort-in-sort-graph
                               :sort (-> sort sort-of)
                               :sort-graph (-> sort context-of sort-graph-of))))

;; Rules

(defclass rule-in-context ()
  ((rule :reader rule-of :initarg :rule :type rule)
   (context :reader context-of :initarg :context :type context)))

(defmethod sort-graph-of ((r rule-in-context))
  (-> r rule-of sort-graph-of))

(defmethod signature-of ((r rule-in-context))
  (-> r rule-of signature-of))

(defmethod label-of ((r rule-in-context))
  (-> r rule-of label-of))

(defmethod vars-of ((r rule-in-context))
  (let ((vars (make-hash-table :test #'eq))
        (context (-> r context-of)))
    (loop for vn being the hash-key of (-> r rule-of vars-of)
            using (hash-value vs)
          do (setf (gethash vn vars) (lift-sorts vs context)))
    vars))

(defmethod pattern-of ((r rule-in-context))
  (make-instance 'term-in-context
                 :term (-> r rule-of pattern-of)
                 :context (-> r context-of)))

(defmethod condition-of ((r rule-in-context))
  (when-let (c (-> r rule-of condition-of))
    (make-instance 'term-in-context
                   :term c
                   :context (-> r context-of))))

(defmethod replacement-of ((r rule-in-context))
  (make-instance 'term-in-context
                 :term (-> r rule-of replacement-of)
                 :context (-> r context-of)))

(defmethod print-object ((rule rule-in-context) stream)
  (print-object (rule-of rule) stream))

(defmethod views:html-representation ((rule rule-in-context) &optional id)
  (views:html-representation (rule-of rule) id))

(views:defview 👀parts (rule rule-in-context)
  (parts-of-rule-view rule))

;; Equations

(defclass equation-in-context ()
  ((equation :reader equation-of :initarg :equation :type equation)
   (context :reader context-of :initarg :context :type context)))

(defmethod sort-graph-of ((e equation-in-context))
  (-> e equation-of sort-graph-of))

(defmethod signature-of ((e equation-in-context))
  (-> e equation-of signature-of))

(defmethod label-of ((e equation-in-context))
  (-> e equation-of label-of))

(defmethod vars-of ((e equation-in-context))
  (let ((vars (make-hash-table :test #'eq))
        (context (-> e context-of)))
    (loop for vn being the hash-key of (-> e equation-of vars-of)
            using (hash-value vs)
          do (setf (gethash vn vars) (lift-sorts vs context)))
    vars))

(defmethod left-pattern-of ((e equation-in-context))
  (make-instance 'term-in-context
                 :term (-> e equation-of left-pattern-of)
                 :context (-> e context-of)))

(defmethod right-pattern-of ((e equation-in-context))
  (make-instance 'term-in-context
                 :term (-> e equation-of right-pattern-of)
                 :context (-> e context-of)))

(defmethod condition-of ((e equation-in-context))
  (when-let (c (-> e equation-of condition-of))
    (make-instance 'term-in-context
                   :term c
                   :context (-> e context-of))))

(defmethod print-object ((equation equation-in-context) stream)
  (print-object (equation-of equation) stream))

(defmethod views:html-representation ((equation equation-in-context) &optional id)
  (views:html-representation (equation-of equation) id))
