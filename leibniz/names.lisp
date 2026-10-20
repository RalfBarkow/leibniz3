;;;; Operator and variable names
;;
;;;; Copyright (c) 2025-2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.names)

;;
;; Names are much like Lisp symbols, but they carry
;; additional information about their syntactic properties
;; in terms and operators.
;;
;; Like symbols, they are interned (immutable, deduplicated)
;; such that they can be compared with #'eq in term manipulations.
;;

(defclass op-name () ())

(defmethod equal? ((a op-name) (b op-name))
  (eq a b))

(defclass identifier-op-name (op-name)
  ((identifier :reader identifier-of :initarg :identifier
               :type string)))

(defmethod identifier-of ((op-name op-name))
  nil)

(defclass prefix-op-name (identifier-op-name) ())

(defclass infix-op-name (identifier-op-name) ())

(defclass noarg-op-name (identifier-op-name) ())

(defclass sort-name (identifier-op-name) ())

(defclass bracket-op-name (op-name) ())

(defclass subscript-op-name (op-name) ())

(defclass superscript-op-name (op-name) ())

(defclass tuple-op-name (op-name) ())

(defclass var-name ()
  ((identifier :reader identifier-of :initarg :identifier)))

;; Define a sort order for op names:
;; noarg < prefix < infix < other

(defgeneric op-name-index (n)
  (:method ((n noarg-op-name)) 1)
  (:method ((n prefix-op-name)) 2)
  (:method ((n infix-op-name)) 3)
  (:method ((n op-name)) 10))

(defgeneric op-name< (a b)
  (:method ((a op-name) (b op-name))
    (< (op-name-index a) (op-name-index b))))

;; Within a kind of identifier-op-name, use alphabetic ordering.

(defmethod op-name< ((a prefix-op-name) (b prefix-op-name))
  (string< (identifier-of a) (identifier-of b)))

(defmethod op-name< ((a infix-op-name) (b infix-op-name))
  (string< (identifier-of a) (identifier-of b)))

(defmethod op-name< ((a noarg-op-name) (b noarg-op-name))
  (string< (identifier-of a) (identifier-of b)))

(defmethod op-name< ((a sort-name) (b sort-name))
  (string< (identifier-of a) (identifier-of b)))

;;
;; The global name register
;;
;; A hash table containing for each name kind (a keyword)
;; either a unique name or another hash table for lookup
;; by identifier (a string).
;;

(defvar *names* nil)

(eval-when (:load-toplevel :execute)
  (unless *names*
    (setf *names* (make-hash-table :test #'eq))
    ;; Singleton name kinds: the unique name object is created right here.
    (setf (gethash :bracket *names*)
          (make-instance 'bracket-op-name))
    (setf (gethash :subscript *names*)
          (make-instance 'subscript-op-name))
    (setf (gethash :superscript *names*)
          (make-instance 'superscript-op-name))
    (setf (gethash :tuple *names*)
          (make-instance 'tuple-op-name))
    ;; Name kinds based on an identifier: create an empty hash table.
    (setf (gethash :prefix *names*)
          (make-hash-table :test #'equal))
    (setf (gethash :infix *names*)
          (make-hash-table :test #'equal))
    (setf (gethash :noarg *names*)
          (make-hash-table :test #'equal))
    (setf (gethash :sort *names*)
          (make-hash-table :test #'equal))
    (setf (gethash :var *names*)
          (make-hash-table :test #'equal))))

(defun name (kind &optional identifier)
  (let ((names-of-kind (gethash kind *names*)))
    (if identifier
        (progn
          (assert (typep names-of-kind 'hash-table))
          (or (gethash identifier names-of-kind)
              (let ((name (make-instance (name-class kind)
                                         :identifier identifier)))
                (setf (gethash identifier names-of-kind)
                      name))))
        (progn
          (assert (typep names-of-kind 'op-name))
          names-of-kind))))

(defun name-class (kind)
  (case kind
    (:prefix 'prefix-op-name)
    (:infix 'infix-op-name)
    (:noarg 'noarg-op-name)
    (:sort 'sort-name)
    (:var 'var-name)))

;;
;; Text representations for names
;;

(defmethod print-object ((name prefix-op-name) stream)
  (write-string (-> name identifier-of) stream)
  (write-string "(•, …)" stream))

(defmethod print-object ((name infix-op-name) stream)
  (write-string "•" stream)
  (write-string (-> name identifier-of) stream)
  (write-string "•" stream))

(defmethod print-object ((name noarg-op-name) stream)
  (write-string (-> name identifier-of) stream))

(defmethod print-object ((name sort-name) stream)
  (write-string (-> name identifier-of) stream))

(defmethod print-object ((name var-name) stream)
  (write-string (-> name identifier-of) stream)
  (write-string "_" stream))

(defmethod print-object ((name bracket-op-name) stream)
  (write-string "•[•, …]" stream))

(defmethod print-object ((name subscript-op-name) stream)
  (write-string "•\\(•, …)" stream))

(defmethod print-object ((name superscript-op-name) stream)
  (write-string "•^(•, …)" stream))

(defmethod print-object ((name tuple-op-name) stream)
  (write-string "(•, •, …)" stream))

;;
;; HTML representations for names
;;

(defmethod views:html-representation ((name op-name) &optional id)
  (declare (ignore id))
  (views:html
    (views:esc (princ-to-string name))))

;; For identifier-based names, the HTML representation is used to
;; render terms, so it must be just the identifier.

(defmethod views:html-representation ((name identifier-op-name) &optional id)
  (declare (ignore id))
  (views:html
    (views:esc (identifier-of name))))
