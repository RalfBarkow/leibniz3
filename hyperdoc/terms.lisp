;;;; Terms
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.terms)

;; The term base class

(defclass term ()
  ((sorts :reader sorts-of :initarg :sorts :type list)))

;; Operator-based terms

(defclass op-term (term)
  ((op-name :reader op-name-of :initarg :op-name :type op-name)
   (args :reader args-of :initarg :args :type list)))

(defmethod equal? ((a op-term) (b op-term))
  (and (eq (op-name-of a) (op-name-of b))
       (equal? (args-of a) (args-of b))))

(defmethod op-name ((term op-term))
  (op-name-of term))

(defmethod print-object ((term op-term) stream)
  (print-leibniz-syntax term stream))

(defmethod print-leibniz-syntax ((term op-term) stream)
  (loop for item in (syntax-items (op-name-of term) (args-of term))
        do (print-leibniz-syntax item stream)))

;; Variable terms

(defclass var-term (term)
  ((var-name :reader var-name-of :initarg :var-name :type var-name)))

(defmethod equal? ((a var-term) (b var-term))
  (eq (var-name-of a) (var-name-of b)))

(defmethod op-name ((term var-term))
  nil)

(defmethod print-object ((term var-term) stream)
  (print-leibniz-syntax term stream))

(defmethod print-leibniz-syntax ((term var-term) stream)
  (print-leibniz-syntax (var-name-of term) stream))

;; Literal terms

(defclass literal-term (term)
  ((value :reader value-of :initarg :value :type (or number string))))

(defmethod equal? ((a literal-term) (b literal-term))
  (equal? (value-of a) (value-of b)))

(defmethod op-name ((term literal-term))
  nil)

(defmethod print-object ((term literal-term) stream)
  (print-leibniz-syntax term stream))

(defmethod print-leibniz-syntax ((term literal-term) stream)
  (print-object (value-of term) stream))

;; Make terms from declarations and signatures

(defgeneric make-term (signature term%))

(defmethod make-term (signature (term% op-term%))
  (let* ((op-name (op-name-of term%))
         (args (mapcar #'(lambda (arg%)
                           (make-term signature arg%))
                       (args-of term%)))
         (sorts (lookup-sorts signature op-name (mapcar #'sorts-of args))))
    (make-instance 'op-term
                   :op-name op-name
                   :args args
                   :sorts sorts)))

(defmethod make-term (signature (term% var-term%))
  (when-let (sort (sort-of term%))
    (assert (has-sort? (sort-graph-of signature) sort))
    (make-instance 'var-term
                   :var-name (var-name-of term%)
                   :sorts (list sort))))

(defmethod make-term (signature (term% literal-term%))
  (make-instance 'literal-term
                 :value (value-of term%)
                 :sorts (lookup-literal-sorts signature (value-of term%))))

;;
;; HTML representations for terms
;;

(defmethod views:html-representation ((term op-term) &optional id)
  (if id
      (views:html
        (:span :id id
               (raw-term-as-html term)))
      (raw-term-as-html term)))

(defun raw-term-as-html (term)
  (loop for item in (syntax-items (op-name-of term) (args-of term))
        do (views:html
             (views:html-representation item))))

(defmethod views:html-representation ((term var-term) &optional id)
  (let ((name (-> term var-name-of identifier-of)))
    (views:html
      (:span :class "var" :id id (views:esc name))))
  (when-let (sort (some-> term sort-of identifier-of))
    (views:html
      (views:esc ":")
      (:span :class "sort" (views:esc sort)))))

(defmethod views:html-representation ((term literal-term) &optional id)
  (let ((value-str (-> term value-of princ-to-string)))
    (views:html
      (:span :class "literal" :id id (views:esc value-str)))))

