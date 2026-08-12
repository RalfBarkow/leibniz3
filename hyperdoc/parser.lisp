;;;; Parser
;;
;;;; Copyright (c) 2025-2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.parser)

;;
;; Identifiers
;;

(defun identifier-character? (c)
  (and (or (member (general-category c)
                   '("Ll" "Lm" "Lo" "Lt" "Lu" "Sc" "Sk" "Sm" "So")
                   :test #'equal)
           (find c "-*/☰□"))
       ;; Exceptions:
       ;;  ^ is in category Sk
       ;;  ⊆ is in category Sm
       (not (find c "^⊆"))
       t))

(defun not-reserved-identifier? (s)
  (if (member (text s)
              '("⇒" "|" "=")
              :test 'equal)
      nil
      s))

(defrule positive-decimal-digit (or "1" "2" "3" "4" "5" "6" "7" "8" "9"))

(defrule decimal-digit (or "0" positive-decimal-digit))

(defrule identifier (and (identifier-character? character)
                         (* (or "."
                                decimal-digit
                                (identifier-character? character)))))

(defrule op-identifier (not-reserved-identifier? (and identifier (! "_")))
  (:function first)
  (:function text))

(defrule var-identifier (and identifier "_")
  (:function first)
  (:function text))

;;
;; Numbers
;;

(defrule raw-integer (and (? "-") (+ decimal-digit))
  (:lambda (list)
    (parse-integer (text list) :radix 10)))

(defrule integer-number raw-integer
  (:lambda (i)
    (leibniz:make-literal :value i)))

(defrule rational-number (and raw-integer
                              "/"
                              positive-decimal-digit (* decimal-digit))
  (:destructure (numerator slash first-denominator-digit denominator-digits)
    (declare (ignore slash))
    (let ((denominator (parse-integer
                        (text (cons first-denominator-digit denominator-digits))
                        :radix 10)))
      (leibniz:make-literal :value (/ numerator denominator)))))

(defrule fp-number (and raw-integer
                        (& (or "." "e" "E"))
                        (? (and "." (* decimal-digit)))
                        (? (and (or "e" "E") raw-integer)))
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
      (leibniz:make-literal
       :value (parse-float:parse-float (str:concat integer fraction exponent))))))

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

;; We can't name this rule "string" because "string" is a
;; symbol implicitly imported from Common Lisp. See warning
;; in the esrap manual (section "Nonterminal):
;; https://scymtym.github.io/esrap/
(defrule string-literal (and #\" (* string-item) #\")
  (:destructure (left-quote string right-quote)
    (declare (ignore left-quote right-quote))
    (leibniz:make-literal :value (text string))))

;;
;; Literals
;;

(defrule literal (or integer-number rational-number fp-number string-literal))

;;
;; Whitespace
;;

(defrule whitespace (+ (or #\space #\tab #\newline))
  (:constant nil))

;;
;; Terms
;;

(defrule arg-list (and (* (and term (? whitespace) ",")) term)
  (:destructure (initial-args last-arg)
    (append (mapcar #'first initial-args) (list last-arg))))

(defrule literal-term (and (? whitespace) literal)
  (:function second))

(defrule parenthesized-term (and (? whitespace) "("
                                 term 
                                 (? whitespace) ")")
  (:function third))

(defrule tuple-term (and (? whitespace) "("
                         arg-list
                         (? whitespace) (? ",") (? whitespace) ")")
  (:destructure (ws1 lp args ws2 comma ws3 rp)
    (declare (ignore ws1 ws2 ws3 lp rp comma))
    (leibniz:make-tst :op (leibniz:name :tuple) :args args)))

(defrule prefix-op-term (and (? whitespace) op-identifier
                             "(" arg-list (? whitespace) ")")
  (:destructure (ws1 op lp args ws2 rp)
    (declare (ignore ws1 ws2 lp rp))
    (leibniz:make-tst :op (leibniz:name :prefix op) :args args)))

(defrule noarg-op-term (and (? whitespace) op-identifier)
  (:function second)
  (:lambda (string)
    (leibniz:make-tst :op (leibniz:name :noarg string))))

(defrule sort-specification (and (? whitespace) ":" (? whitespace)
                                 op-identifier))

(defrule var-term (and (? whitespace) var-identifier
                       (? sort-specification))
  (:destructure (ws var-id sort-spec)
    (declare (ignore ws))
    (if sort-spec
        (leibniz:make-var-spec :name (leibniz:name :var var-id)
                               :sort (leibniz:name :noarg (fourth sort-spec)))
        (leibniz:make-var-spec :name (leibniz:name :var var-id)))))

(defrule simple-term (or literal-term
                         parenthesized-term
                         tuple-term
                         prefix-op-term
                         noarg-op-term
                         var-term))

(defrule bracket-term (and simple-term "[" arg-list "]")
  (:destructure (term lb args rb)
    (declare (ignore lb rb))
    (leibniz:make-tst :op (leibniz:name :bracket) :args (list* term args))))

(defrule subscript-term (and simple-term (? whitespace) "\\(" arg-list ")")
  (:destructure (term ws lb args rb)
    (declare (ignore ws lb rb))
    (leibniz:make-tst :op (leibniz:name :subscript) :args (list* term args))))

(defrule superscript-term (and simple-term (? whitespace) "^(" arg-list ")")
  (:destructure (term ws lb args rb)
    (declare (ignore ws lb rb))
    (leibniz:make-tst :op (leibniz:name :superscript) :args (list* term args))))

(defrule non-infix-term (or bracket-term
                            subscript-term
                            superscript-term
                            simple-term))

(defun all-equal? (list)
  (let ((unique-items (reduce #'(lambda (unique-items item)
                                  (adjoin item unique-items :test #'equal))
                              list
                              :initial-value nil)))
    (= 1 (length unique-items))))

(defrule infix-term (and non-infix-term
                         (+ (and (? whitespace) op-identifier
                                 (? whitespace) non-infix-term)))
  (:destructure (left-arg right-args)
    (when (all-equal? (mapcar #'second right-args))
      (reduce #'(lambda (term op-arg)
                  (let ((op (second op-arg))
                        (arg (fourth op-arg)))
                    (leibniz:make-tst :op (leibniz:name :infix op)
                                      :args (list term arg))))
              right-args
              :initial-value left-arg))))

(defun all-ops-same? (term)
  term)

(defrule valid-infix-term (all-ops-same? infix-term))

(defrule term (or valid-infix-term non-infix-term))

;;
;; Sort declarations
;;

(defrule sort-declaration sort-name
  (:lambda (name)
    (leibniz:make-sort-declaration :name name)))

(defrule subsort-declaration (and sort-name
                                  (? whitespace) "⊆" (? whitespace)
                                  sort-name)
  (:destructure (name1 ws1 subsort-symbol ws2 name2)
    (declare (ignore ws1 ws2 subsort-symbol))
    (leibniz:make-subsort-declaration
     :subsort-name name1
     :supersort-name name2)))

;;
;; Op declarations
;;

(defrule sort-name (and (? whitespace) noarg-op-term)
  (:function second)
  (:function leibniz::tst-op))

(defrule sort-names (and sort-name
                         (* (and (? whitespace) "," sort-name)))
  (:destructure (first-sort more-sorts)
    (cons first-sort (mapcar #'third more-sorts))))

(defrule prefix-op-with-args (and (? whitespace) op-identifier
                                  "(" sort-names (? whitespace) ")")
  (:destructure (ws1 name lp sorts ws2 rp)
    (declare (ignore ws1 ws2 lp rp))
    (cons (leibniz:name :prefix name) sorts)))

(defrule infix-op-with-args (and sort-name (? whitespace) op-identifier sort-name)
  (:destructure (left ws op right)
    (declare (ignore ws))
    (list (leibniz:name :infix op) left right)))

(defrule bracket-op-with-args (and sort-name
                                   "[" sort-names (? whitespace) "]")
  (:destructure (first-sort lb more-sorts ws rb)
    (declare (ignore ws lb rb))
    (list* (leibniz:name :bracket) first-sort more-sorts)))

(defrule subscript-op-with-args (and sort-name (? whitespace)
                                     "\\(" sort-names (? whitespace) ")")
  (:destructure (first-sort ws1 lb more-sorts ws2 rb)
    (declare (ignore ws1 ws2 lb rb))
    (list* (leibniz:name :subscript) first-sort more-sorts)))

(defrule superscript-op-with-args (and sort-name (? whitespace)
                                       "^(" sort-names (? whitespace) ")")
  (:destructure (first-sort ws1 lb more-sorts ws2 rb)
    (declare (ignore ws1 ws2 lb rb))
    (list* (leibniz:name :superscript) first-sort more-sorts)))

(defrule noarg-op noarg-op-term
  (:lambda (op)
    (list (leibniz::tst-op op))))

(defrule op-with-args (or prefix-op-with-args
                          infix-op-with-args
                          bracket-op-with-args
                          subscript-op-with-args
                          superscript-op-with-args
                          noarg-op))

(defrule op-declaration (and op-with-args
                             (? whitespace) ":" (? whitespace)
                             sort-names)
  (:destructure (op-args ws1 colon ws2 sorts)
    (declare (ignore ws1 ws2 colon))
    (leibniz:make-op-declaration :name (first op-args)
                                 :arg-sort-names (rest op-args)
                                 :sort-names sorts)))

;;
;; Rule and axiom declarations
;;

(defrule rule-label (and op-identifier
                         (? (and "[" integer-number "]"))
                          ":")
  (:destructure (id order-in-brackets colon)
    (declare (ignore colon))
    (list id
          (some-> order-in-brackets second leibniz::literal-value))))

(defrule condition-clause (and (? whitespace) "|" term)
  (:destructure (ws bar condition)
    (declare (ignore ws bar))
    condition))

(defrule rule-declaration (and (? rule-label)
                               term
                               (? whitespace) "⇒" (? whitespace)
                               term
                               (? condition-clause))
  (:destructure (label pattern ws1 arrow ws2 replacement condition)
    (declare (ignore ws1 ws2 arrow))
    (leibniz:make-rule-declaration :label label
                                   :pattern pattern
                                   :condition condition
                                   :replacement replacement)))

(defrule axiom-declaration (and term
                                (? whitespace) "=" (? whitespace)
                                term
                                (? condition-clause))
  (:destructure (left ws1 arrow ws2 right condition)
    (declare (ignore ws1 ws2 arrow))
    (leibniz:make-axiom-declaration :left-pattern left
                                    :right-pattern right
                                    :condition condition)))
