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

(defclass identifier-op-name (op-name)
  ((identifier :reader identifier-of :initarg :identifier
               :type string)))

(defmethod identifier-of ((op-name op-name))
  nil)

(defclass prefix-op-name (identifier-op-name) ())

(defclass infix-op-name (identifier-op-name) ())

(defclass noarg-op-name (identifier-op-name) ())

(defclass bracket-op-name (op-name) ())

(defclass subscript-op-name (op-name) ())

(defclass superscript-op-name (op-name) ())

(defclass tuple-op-name (op-name) ())

(defclass var-name ()
  ((identifier :reader identifier-of :initarg :identifier)))

;;
;; The global name register
;;
;; A hash table containing for each name kind (a keyword)
;; either a unique name or another hash table for lookup
;; by identifier (a string).
;;

(defvar *names*)

(eval-when (:load-toplevel :execute)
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
  ;; Variable names are kept separate from :noarg names for terms.
  (setf (gethash :var *names*)
        (make-hash-table :test #'equal)))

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
;; Support code for printing terms
;;

(defgeneric print-op-with-args (op-name args stream))

(defun print-separated-by-commas (items stream)
  (loop for rest on items
        do (print-object (first rest) stream)
        unless (null (cdr rest))
          do (write-string ", " stream)))

(defmethod print-op-with-args ((name prefix-op-name) args stream)
  (write-string (identifier-of name) stream)
  (write-string "(" stream)
  (print-separated-by-commas args stream)
  (write-string ")" stream))

(defgeneric op-name (arg))

(defun print-arg-parenthesized (arg parenthesize? stream)
  (when parenthesize?
    (write-string "(" stream))
  (print-object arg stream)
  (when parenthesize?
    (write-string ")" stream)))

(defmethod print-op-with-args ((name infix-op-name) args stream)
  (assert (equal 2 (length args)))
  (let* ((left-op-name (op-name (first args)))
         (left-parenthesize (and (typep left-op-name 'infix-op-name)
                                 (not (equalp left-op-name name))))
         (right-op-name (op-name (second args)))
         (right-parenthesize (typep right-op-name 'infix-op-name)))
    (print-arg-parenthesized (first args) left-parenthesize stream)
    (write-string " " stream)
    (write-string (identifier-of name) stream)
    (write-string " " stream)
    (print-arg-parenthesized (second args) right-parenthesize stream)))

(defmethod print-op-with-args ((name noarg-op-name) args stream)
  (assert (null args))
  (write-string (identifier-of name) stream))

(defmethod print-op-with-args ((name bracket-op-name) args stream)
  (assert (< 1 (length args)))
  (print-object (first args) stream)
  (write-string "[" stream)
  (print-separated-by-commas (rest args) stream)
  (write-string "]" stream))

(defmethod print-op-with-args ((name subscript-op-name) args stream)
  (assert (< 1 (length args)))
  (print-object (first args) stream)
  (write-string "\\(" stream)
  (print-separated-by-commas (rest args) stream)
  (write-string ")" stream))

(defmethod print-op-with-args ((name superscript-op-name) args stream)
  (assert (< 1 (length args)))
  (print-object (first args) stream)
  (write-string "^(" stream)
  (print-separated-by-commas (rest args) stream)
  (write-string ")" stream))

(defmethod print-op-with-args ((name tuple-op-name) args stream)
  (assert (< 1 (length args)))
  (write-string "(" stream)
  (print-separated-by-commas args stream)
  (write-string ")" stream))
