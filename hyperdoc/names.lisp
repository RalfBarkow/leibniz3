;;;; Operator and variable names
;;
;;;; Copyright (c) 2025 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz)

(defclass op-name () ())

(defclass identifier-op-name (op-name)
  ((symbol :reader symbol-of :initarg :symbol)))

(defclass prefix-op-name (identifier-op-name) ())

(defclass infix-op-name (identifier-op-name) ())

(defclass noarg-op-name (identifier-op-name) ())

(defclass bracket-op-name (op-name) ())

(defclass subscript-op-name (op-name) ())

(defclass superscript-op-name (op-name) ())

(defclass tuple-op-name (op-name) ())

(defclass var-name ()
  ((symbol :reader symbol-of :initarg :symbol)))

(defvar *names*)

(eval-when (:load-toplevel :execute)
  (setf *names* (make-hash-table :test #'eq))
  (setf (gethash :bracket *names*)
        (make-instance 'bracket-op-name))
  (setf (gethash :subscript *names*)
        (make-instance 'subscript-op-name))
  (setf (gethash :superscript *names*)
        (make-instance 'superscript-op-name))
  (setf (gethash :tuple *names*)
        (make-instance 'tuple-op-name))
  (setf (gethash :prefix *names*)
        (make-hash-table :test #'eq))
  (setf (gethash :infix *names*)
        (make-hash-table :test #'eq))
  (setf (gethash :noarg *names*)
        (make-hash-table :test #'eq))
  (setf (gethash :var *names*)
        (make-hash-table :test #'eq)))

(defun name (kind &optional symbol)
  (let ((names-of-kind (gethash kind *names*)))
    (if symbol
        (progn
          (assert (typep names-of-kind 'hash-table))
          (or (gethash symbol names-of-kind)
              (let ((name (make-instance (name-class kind)
                                         :symbol symbol)))
                (setf (gethash symbol names-of-kind)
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

(defmethod print-object ((name prefix-op-name) stream)
  (write-string (-> name symbol-of symbol-name) stream)
  (write-string "(•, …)" stream))

(defmethod print-object ((name infix-op-name) stream)
  (write-string "•" stream)
  (write-string (-> name symbol-of symbol-name) stream)
  (write-string "•" stream))

(defmethod print-object ((name noarg-op-name) stream)
  (write-string (-> name symbol-of symbol-name) stream))

(defmethod print-object ((name var-name) stream)
  (write-string (-> name symbol-of symbol-name) stream)
  (write-string "_" stream))

(defmethod print-object ((name bracket-op-name) stream)
  (write-string "•[•, …]" stream))

(defmethod print-object ((name subscript-op-name) stream)
  (write-string "•\\(•, …)" stream))

(defmethod print-object ((name superscript-op-name) stream)
  (write-string "•^(•, …)" stream))

(defmethod print-object ((name tuple-op-name) stream)
  (write-string "(•, •, …)" stream))
