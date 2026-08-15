;;;; Declarations used in context definitions
;;
;;;; Copyright (c) 2025-2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.declarations)

;;
;; Structures for representing declarations
;;

(defstruct term)

(defstruct (op-term (:include term))
  (op nil :read-only t :type op-name)
  (args nil :read-only t :type list))

(defstruct (var-term (:include term))
  (name nil :read-only t :type var-name)
  (sort nil :read-only t :type (or null op-name)))

(defstruct (literal-term (:include term))
  (value nil :read-only t :type (or number string)))

;; Can't use "declaration" because it's a symbol in package CL
(defstruct %declaration)

(defstruct (sort-declaration (:include %declaration))
  (name nil :read-only t :type op-name))

(defstruct (subsort-declaration (:include %declaration))
  (subsort-name nil :read-only t :type op-name)
  (supersort-name nil :read-only t :type op-name))

(defstruct (op-declaration (:include %declaration))
  (name nil :read-only t :type op-name)
  (arg-sort-names nil :read-only t :type list)
  (sort-names nil :read-only t :type list))

(defstruct (rule-declaration (:include %declaration))
  (label nil :read-only t)
  (var-declarations nil :read-only t :type list)
  (pattern nil :read-only t :type term)
  (condition nil :read-only t :type (or null term))
  (replacement nil :read-only t :type term))

(defstruct (axiom-declaration (:include %declaration))
  (var-declarations nil :read-only t :type list)
  (left-pattern nil :read-only t :type term)
  (right-pattern nil :read-only t :type term)
  (condition nil :read-only t :type (or null term)))

;;
;; Text representations for declarations
;;

(defmethod op-name ((term op-term))
  (op-term-op term))

(defmethod op-name ((term var-term))
  (declare (ignore term))
  nil)

(defmethod op-name ((term literal-term))
  (declare (ignore term))
  nil)

(defmethod op-name ((sort-name op-name))
  nil)

(defmethod print-object ((term op-term) stream)
  (print-leibniz-syntax term stream))

(defmethod print-leibniz-syntax ((term op-term) stream)
  (loop for item in (syntax-items (op-term-op term) (op-term-args term))
        do (print-leibniz-syntax item stream)))

(defmethod print-object ((term var-term) stream)
  (print-leibniz-syntax term stream))

(defmethod print-leibniz-syntax ((term var-term) stream)
  (print-leibniz-syntax (var-term-name term) stream)
  (when-let (sort (var-term-sort term))
    (write-string ":" stream)
    (print-leibniz-syntax sort stream)))

(defmethod print-object ((term literal-term) stream)
  (print-leibniz-syntax term stream))

(defmethod print-leibniz-syntax ((term literal-term) stream)
  (print-object (literal-term-value term) stream))

(defmethod print-leibniz-syntax ((decl sort-declaration) stream)
  (princ (sort-declaration-name decl) stream))

(defmethod print-leibniz-syntax ((decl subsort-declaration) stream)
  (princ (subsort-declaration-subsort-name decl) stream)
  (write-string " ⊆ " stream)
  (princ (subsort-declaration-supersort-name decl) stream))

(defmethod print-leibniz-syntax ((decl op-declaration) stream)
  (loop for item in (syntax-items (op-declaration-name decl)
                                  (op-declaration-arg-sort-names decl))
        do (print-leibniz-syntax item stream))
  (write-string " : " stream)
  (loop for item in (insert-commas (op-declaration-sort-names decl))
        do (print-leibniz-syntax item stream)))

(defmethod print-leibniz-syntax ((decl rule-declaration) stream)
  (when-let (label (rule-declaration-label decl))
    (print-object (first label) stream)
    (when-let (index (second label))
      (write-string "[" stream)
      (print-object (second label) stream)
      (write-string "]" stream))
    (write-string ": " stream))
  (loop for var in (rule-declaration-var-declarations decl)
        do (print-leibniz-syntax var stream)
           (write-string ", " stream))
  (print-leibniz-syntax (rule-declaration-pattern decl) stream)
  (write-string " ⇒ " stream)
  (print-leibniz-syntax (rule-declaration-replacement decl) stream)
  (when-let (condition (rule-declaration-condition decl))
    (write-string " | " stream)
    (print-leibniz-syntax condition stream)))

(defmethod print-leibniz-syntax ((decl axiom-declaration) stream)
  (loop for var in (axiom-declaration-var-declarations decl)
        do (print-leibniz-syntax var stream)
           (write-string ", " stream))
  (print-leibniz-syntax (axiom-declaration-left-pattern decl) stream)
  (write-string " = " stream)
  (print-leibniz-syntax (axiom-declaration-right-pattern decl) stream)
  (when-let (condition (axiom-declaration-condition decl))
    (write-string " | " stream)
    (print-leibniz-syntax condition stream)))

;;
;; print-object is print-leibniz-syntax for all declarations
;;

(defmethod print-object ((decl %declaration) stream)
  (print-leibniz-syntax decl stream))

;;
;; HTML representations for declarations
;;

(defmethod views:html-representation ((term op-term) &optional id)
  (declare (ignore term id))
  )

(defmethod views:html-representation ((term var-term) &optional id)
  (let ((name (-> term var-term-name identifier-of)))
    (views:html
      (:span :class "var" :id id (views:esc (str:substring 0 -1 name)))
      (:span :class "var-name-suffix" (views:esc "_"))))
  (when-let (sort (some-> term var-term-sort identifier-of))
    (views:html
      (views:esc ":")
      (:span :class "sort" (views:esc sort)))))

(defmethod views:html-representation ((term literal-term) &optional id)
  (let ((value-str (-> term literal-term-value princ-to-string)))
    (views:html
      (:span :class "literal" :id id (views:esc value-str)))))

(defmethod views:html-representation ((decl sort-declaration) &optional id)
  (let ((sort (-> decl sort-declaration-name identifier-of)))
    (views:html
      (:span :class "sort" :id id (views:esc sort)))))

(defmethod views:html-representation ((decl subsort-declaration) &optional id)
  (let ((subsort (-> decl subsort-declaration-subsort-name identifier-of))
        (supersort (-> decl subsort-declaration-supersort-name identifier-of)))
    (views:html
      (:span :class "subsort" :id id
             (:span :class "sort" (views:esc subsort))
             (views:esc " ⊆ ")
             (:span :class "sort" (views:esc supersort))))))

(defmethod views:html-representation ((decl op-declaration) &optional id)
  ;; (print-op-with-args (op-declaration-name decl)
  ;;                     (op-declaration-arg-sort-names decl)
  ;;                     stream)
  (views:html
    (:span :id id
           (views:esc " : ")
           (loop for item in (-> decl op-declaration-sort-names insert-commas)
                 do (views:html-representation item)))))
