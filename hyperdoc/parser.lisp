;;;; Parser
;;
;;;; Copyright (c) 2025 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.parser)

;;
;; Identifiers
;;

(defun identifier-character? (c)
  (and (or (member (general-category c)
                   '("Ll" "Lm" "Lo" "Lt" "Lu" "Sc" "Sk" "Sm" "So")
                   :test #'equal)
           (find c "-*/☰□"))
       (not (eq c #\^)) ;; is in category Sk
       t))

(defrule decimal-digit (or "0" "1" "2" "3" "4" "5" "6" "7" "8" "9"))

(defrule identifier (and (identifier-character? character)
                         (* (or "."
                                decimal-digit
                                (identifier-character? character)))))

(defrule op-identifier identifier
  (:lambda (list)
    (intern (text list) "LEIBNIZ.IDENTIFIERS")))

(defrule var-identifier (and identifier "_")
  (:lambda (list)
    (intern (text list) "LEIBNIZ.IDENTIFIERS")))

;;
;; Literals
;;

(defrule integer-number (and (? "-") (+ decimal-digit))
  (:lambda (list)
    (parse-integer (text list) :radix 10)))

;;
;; Whitespace
;;

(defrule whitespace (+ (or #\space #\tab #\newline))
  (:constant nil))

