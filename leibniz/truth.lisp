;;;; Logical truth for use in Lisp code
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.truth)

(defvar *truth-context* nil)

(defun load-truth-context ()
  (unless *truth-context*
    (setf *truth-context* (find-context "leibniz" "Logical truth"))))

(defun term-true ()
  (load-truth-context)
  (make-term (signature-of *truth-context*) (parse-term "⊤")))

(defun term-false ()
  (load-truth-context)
  (make-term (signature-of *truth-context*) (parse-term "⊥")))

(defun sort-boolean ()
  (load-truth-context)
  (let ((sort-name (leibniz.names:name :sort "𝔹")))
    (assert-has-sort (-> *truth-context* signature-of sort-graph-of)
                     sort-name)
    sort-name))
