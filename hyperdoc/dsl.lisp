;;;; Embedded DSL for constructing contexts from Lisp code
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.dsl)

(defun sort-graph (&rest declarations)
  (let (sort-declarations subsort-declarations)
    (loop for s in declarations
          for decl = (parse-sort-or-subsort-declaration s)
          if (typep decl 'sort-declaration)
            do (push decl sort-declarations)
          else
            do (push decl subsort-declarations))
    (make-sort-graph sort-declarations subsort-declarations)))

(defun signature (sort-graph &rest declarations)
  (make-signature sort-graph
                  (mapcar #'parse-op-declaration declarations)))
