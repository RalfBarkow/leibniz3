;;;; Contexts
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.contexts)

;;
;; Contexts are the basic unit of code
;;

(defclass context ()
  ((declarations :reader declarations-of :type context-declarations
                 :initarg :declarations)))
