;;;; Declarations used in context definitions
;;
;;;; Copyright (c) 2025-2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.declarations)

;;
;; Structures for representing declarations
;;

(defstruct op-term
  (op nil :read-only t :type op-name)
  (args nil :read-only t :type list))

(defstruct var-term
  (name nil :read-only t :type var-name)
  (sort nil :read-only t :type (or null op-name)))

(defstruct literal-term
  (value nil :read-only t :type (or number string)))

(deftype term ()
  '(or op-term var-term literal-term))

(defstruct sort-declaration
  (name nil :read-only t :type op-name))

(defstruct subsort-declaration
  (subsort-name nil :read-only t :type op-name)
  (supersort-name nil :read-only t :type op-name))

(defstruct op-declaration
  (name nil :read-only t :type op-name)
  (arg-sort-names nil :read-only t :type list)
  (sort-names nil :read-only t :type list))

(defstruct rule-declaration
  (label nil :read-only t)
  (var-declarations nil :read-only t :type list)
  (pattern nil :read-only t :type term)
  (condition nil :read-only t :type (or null term))
  (replacement nil :read-only t :type term))

(defstruct axiom-declaration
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

(defmethod print-object ((term op-term) stream)
  (print-op-with-args (op-term-op term) (op-term-args term) stream))

(defmethod print-object ((term var-term) stream)
  (print-object (var-term-name term) stream)
  (when-let (sort (var-term-sort term))
    (write-string ":" stream)
    (print-object sort stream)))

(defmethod print-object ((term literal-term) stream)
  (print-object (literal-term-value term) stream))

(defmethod print-object ((decl sort-declaration) stream)
  (princ (sort-declaration-name decl) stream))

(defmethod print-object ((decl subsort-declaration) stream)
  (princ (subsort-declaration-subsort-name decl) stream)
  (write-string " ⊆ " stream)
  (princ (subsort-declaration-supersort-name decl) stream))

(defmethod op-name ((sort-name op-name))
  nil)

(defmethod print-object ((decl op-declaration) stream)
  (print-op-with-args (op-declaration-name decl)
                      (op-declaration-arg-sort-names decl)
                      stream)
  (write-string " : " stream)
  (print-separated-by-commas (op-declaration-sort-names decl) stream))

(defmethod print-object ((decl rule-declaration) stream)
  (when-let (label (rule-declaration-label decl))
    (print-object (first label) stream)
    (when-let (index (second label))
      (write-string "[" stream)
      (print-object (second label) stream)
      (write-string "]" stream))
    (write-string ": " stream))
  (loop for var in (rule-declaration-var-declarations decl)
        do (print-object var stream)
           (write-string ", " stream))
  (print-object (rule-declaration-pattern decl) stream)
  (write-string " ⇒ " stream)
  (print-object (rule-declaration-replacement decl) stream)
  (when-let (condition (rule-declaration-condition decl))
    (write-string " | " stream)
    (print-object condition stream)))

(defmethod print-object ((decl axiom-declaration) stream)
  (loop for var in (axiom-declaration-var-declarations decl)
        do (print-object var stream)
           (write-string ", " stream))
  (print-object (axiom-declaration-left-pattern decl) stream)
  (write-string " = " stream)
  (print-object (axiom-declaration-right-pattern decl) stream)
  (when-let (condition (axiom-declaration-condition decl))
    (write-string " | " stream)
    (print-object condition stream)))
