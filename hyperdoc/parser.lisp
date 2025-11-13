;;;; Parser
;;
;;;; Copyright (c) 2025 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.parser)

(defrule whitespace (+ (or #\space #\tab #\newline))
  (:constant nil))

(defun identifier-character? (c)
  (and (or (member (general-category c)
                   '("Ll" "Lm" "Lo" "Lt" "Lu" "Sc" "Sk" "Sm" "So")
                   :test #'equal)
           (find c "-*/☰□"))
       (not (eq c #\^)) ;; is in category Sk
       t))

(defrule alphanumeric (identifier-character? character))

(defrule identifier (+ alphanumeric)
  (:lambda (list)
    (intern (text list) "LEIBNIZ.IDENTIFIERS")))
