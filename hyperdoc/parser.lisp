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

(defrule positive-decimal-digit (or "1" "2" "3" "4" "5" "6" "7" "8" "9"))

(defrule decimal-digit (or "0" positive-decimal-digit))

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

(defrule rational-number (and integer-number
                              "/"
                              positive-decimal-digit (* decimal-digit))
  (:destructure (numerator slash first-denominator-digit denominator-digits)
    (declare (ignore slash))
    (let ((denominator (parse-integer
                        (text (cons first-denominator-digit denominator-digits))
                        :radix 10)))
      (/ numerator denominator))))

;;
;; Whitespace
;;

(defrule whitespace (+ (or #\space #\tab #\newline))
  (:constant nil))

