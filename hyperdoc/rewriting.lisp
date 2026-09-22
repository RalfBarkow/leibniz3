;;;; Rules and axioms
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.rewriting)

;;
;; A dynamic variable holding the current rewriting context
;;

(defvar *context* nil)

;;
;; Full reduction
;;

(defun reduce-term (term)
  (loop for rule across (rules-of *context*)
        do (multiple-value-bind (new-term rewritten?)
               (apply-rule rule term)
             (when rewritten?
               (return new-term)))
        finally (return term)))
