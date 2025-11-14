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

(defrule fp-number (and integer-number
                        (& (or "." "e" "E"))
                        (? (and "." (* decimal-digit)))
                        (? (and (or "e" "E") integer-number)))
  (:destructure (integer-part test fractional-part exponent-part)
    (declare (ignore test))
    (let* ((*read-default-float-format* 'double-float)
           (integer (princ-to-string integer-part))
           (fraction (if fractional-part
                         (text fractional-part)
                         ".0"))
           (exponent (if exponent-part
                         (str:concat "e" (princ-to-string (second exponent-part)))
                         "e0")))
      (parse-float:parse-float (str:concat integer fraction exponent)))))

;;
;; Strings
;;

(defun not-end-of-string? (c)
  (not (eql #\" c)))

(defrule escaped-quote (and #\\ #\")
  (:destructure (backslash quote)
    (declare (ignore backslash))
    quote))

(defrule string-item (or escaped-quote
                         (not-end-of-string? character)))

(defrule string (and #\" (* string-item) #\")
  (:destructure (left-quote string right-quote)
    (declare (ignore left-quote right-quote))
    (text string)))

;;
;; Whitespace
;;

(defrule whitespace (+ (or #\space #\tab #\newline))
  (:constant nil))

