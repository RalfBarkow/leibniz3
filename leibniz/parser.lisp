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
    (make-instance 'literal-term% :value i)))

(defrule rational-number (and raw-integer
                              "/"
                              positive-decimal-digit (* decimal-digit))
  (:destructure (numerator slash first-denominator-digit denominator-digits)
    (declare (ignore slash))
    (let ((denominator (parse-integer
                        (text (cons first-denominator-digit denominator-digits))
                        :radix 10)))
      (make-instance 'literal-term% :value (/ numerator denominator)))))

(defrule fp-number (and raw-integer
                        (& (or "." "e" "E"))
                        (? (and "." (* decimal-digit)))
                        (? (and (or "e" "E") raw-integer)))
  (:destructure (integer-part _ fractional-part exponent-part)
    (declare (ignore _))
    (let* ((*read-default-float-format* 'double-float)
           (integer (princ-to-string integer-part))
           (fraction (if fractional-part
                         (text fractional-part)
                         ".0"))
           (exponent (if exponent-part
                         (str:concat "d" (princ-to-string (second exponent-part)))
                         "d0")))
      (parse-float:parse-float (str:concat integer fraction exponent)
                               :exponent-character #\d
                               :type 'double-float))))

(defrule fp-infinity (and (? (or "+" "-")) "Inf")
  (:destructure (sign inf)
    (declare (ignore inf))
    (cond
      ((or (null sign)
            (string= sign "+"))
       float-features:double-float-positive-infinity)
      (t float-features:double-float-negative-infinity))))

(defrule fp-nan "NaN"
  (:constant float-features:double-float-nan))

(defrule fp-literal (or fp-nan fp-infinity fp-number)
  (:lambda (value)
    (make-instance 'literal-term% :value value)))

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
    (make-instance 'literal-term% :value (text string))))

;;
;; Literals
;;

(defrule literal (or rational-number fp-literal integer-number string-literal))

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
    (make-instance 'op-term% :op-name (name :tuple) :args args)))

(defrule prefix-op-term (and (? whitespace) op-identifier
                             "(" arg-list (? whitespace) ")")
  (:destructure (ws1 op lp args ws2 rp)
    (declare (ignore ws1 ws2 lp rp))
    (make-instance 'op-term% :op-name (name :prefix op) :args args)))

(defrule noarg-op-term (and (? whitespace) op-identifier)
  (:function second)
  (:lambda (string)
    (make-instance 'op-term% :op-name (name :noarg string))))

(defrule sort-specification (+ (and (? whitespace) ":" (? whitespace)
                                    op-identifier)))

(defrule var-term (and (? whitespace) var-identifier
                       (? sort-specification))
  (:destructure (ws var-id sort-specs)
  (declare (ignore ws))
  (make-instance 'var-term% :var-name (name :var var-id)
                            :sorts (mapcar #'(lambda (sp)
                                               (name :sort (fourth sp)))
                                           sort-specs))))

(defrule simple-term (or literal-term
                         parenthesized-term
                         tuple-term
                         prefix-op-term
                         noarg-op-term
                         var-term))

(defrule bracket-term (and simple-term "[" arg-list "]")
  (:destructure (term lb args rb)
    (declare (ignore lb rb))
    (make-instance 'op-term% :op-name (name :bracket) :args (list* term args))))

(defrule subscript-term (and simple-term (? whitespace) "\\(" arg-list ")")
  (:destructure (term ws lb args rb)
    (declare (ignore ws lb rb))
    (make-instance 'op-term% :op-name (name :subscript) :args (list* term args))))

(defrule superscript-term (and simple-term (? whitespace) "^(" arg-list ")")
  (:destructure (term ws lb args rb)
    (declare (ignore ws lb rb))
    (make-instance 'op-term% :op-name (name :superscript) :args (list* term args))))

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
                    (make-instance 'op-term%
                                   :op-name (name :infix op)
                                   :args (list term arg))))
              right-args
              :initial-value left-arg))))

(defun all-ops-same? (term)
  term)

(defrule valid-infix-term (all-ops-same? infix-term))

(defrule term (or valid-infix-term non-infix-term))

(defun parse-term (text)
  (parse 'term text))

;;
;; Macro generating parsing functions that store the source
;; in the parsed result.
;;

(defmacro def-parser-function (rule-name)
  (let ((parser-function-name
          (->> rule-name
            symbol-name
            (str:concat "PARSE-" )
            intern)))
    `(defun ,parser-function-name (text &optional origin)
       (let ((decl (parse (quote ,rule-name) text)))
         (setf (source-of decl) text)
         (when origin
           (setf (origin-of decl) origin))
         decl))))

;;
;; Term in a page, with origin information
;;

(defrule term-with-origin term
  (:lambda (term)
    (make-instance 'term-with-origin
                   :term term)))

(def-parser-function term-with-origin)

;;
;; Builtin declarations
;;

(defrule builtin-declaration noarg-op-term
  (:lambda (term)
    (make-instance 'builtin-declaration :name (-> term op-name-of identifier-of))))

(def-parser-function builtin-declaration)

;;
;; Sort declarations
;;

(defrule sort-name (and (? whitespace) op-identifier)
  (:function second)
  (:lambda (string)
    (name :sort string)))

(defrule sort-declaration sort-name
  (:lambda (name)
    (make-instance 'sort-declaration :name name)))

(def-parser-function sort-declaration)

(defrule subsort-declaration (and sort-name
                                  (? whitespace) "⊆" (? whitespace)
                                  sort-name)
  (:destructure (name1 ws1 subsort-symbol ws2 name2)
    (declare (ignore ws1 ws2 subsort-symbol))
    (make-instance 'subsort-declaration
                   :subsort name1
                   :supersort name2)))

(def-parser-function subsort-declaration)

(defrule sort-or-subsort-declaration (or subsort-declaration sort-declaration))

(def-parser-function sort-or-subsort-declaration)

;;
;; Op declarations
;;

(defrule sort-names (and sort-name
                         (* (and (? whitespace) "," sort-name)))
  (:destructure (first-sort more-sorts)
    (cons first-sort (mapcar #'third more-sorts))))

(defrule prefix-op-with-args (and (? whitespace) op-identifier
                                  "(" sort-names (? whitespace) ")")
  (:destructure (ws1 name lp sorts ws2 rp)
    (declare (ignore ws1 ws2 lp rp))
    (cons (name :prefix name) sorts)))

(defrule infix-op-with-args (and sort-name (? whitespace) op-identifier sort-name)
  (:destructure (left ws op right)
    (declare (ignore ws))
    (list (name :infix op) left right)))

(defrule bracket-op-with-args (and sort-name
                                   "[" sort-names (? whitespace) "]")
  (:destructure (first-sort lb more-sorts ws rb)
    (declare (ignore ws lb rb))
    (list* (name :bracket) first-sort more-sorts)))

(defrule subscript-op-with-args (and sort-name (? whitespace)
                                     "\\(" sort-names (? whitespace) ")")
  (:destructure (first-sort ws1 lb more-sorts ws2 rb)
    (declare (ignore ws1 ws2 lb rb))
    (list* (name :subscript) first-sort more-sorts)))

(defrule superscript-op-with-args (and sort-name (? whitespace)
                                       "^(" sort-names (? whitespace) ")")
  (:destructure (first-sort ws1 lb more-sorts ws2 rb)
    (declare (ignore ws1 ws2 lb rb))
    (list* (name :superscript) first-sort more-sorts)))

(defrule noarg-op noarg-op-term
  (:lambda (op)
    (list (op-name-of op))))

(defrule op-with-args (or prefix-op-with-args
                          infix-op-with-args
                          bracket-op-with-args
                          subscript-op-with-args
                          superscript-op-with-args
                          noarg-op))

(defrule op-declaration (and op-with-args
                             (+ (and (? whitespace) ":" (? whitespace)
                                     sort-name)))
  (:destructure (op-args sorts)
    (make-instance 'op-declaration
                   :name (first op-args)
                   :args (rest op-args)
                   :sorts (mapcar #'fourth sorts))))

(def-parser-function op-declaration)

;;
;; Rule and equation declarations
;;

(defrule rule-label (and op-identifier
                         (? (and "[" integer-number "]"))
                          ":")
  (:destructure (id order-in-brackets colon)
    (declare (ignore colon))
    (list id
          (some-> order-in-brackets second value-of))))

(defrule equation-label (and op-identifier ":")
  (:destructure (id colon)
    (declare (ignore colon))
    id))

(defrule condition-clause (and (? whitespace) "|" term)
  (:destructure (ws bar condition)
    (declare (ignore ws bar))
    condition))

(defrule var-declaration (and (? whitespace)
                              var-identifier
                              sort-specification
                              (? whitespace) "," (? whitespace))
  (:destructure (ws1 var-id sort-specs ws2 comma ws3)
  (declare (ignore ws1 ws2 ws3 comma))
  (make-instance 'var-term%
                 :var-name (name :var var-id)
                 :sorts (mapcar #'(lambda (sp)
                                    (name :sort (fourth sp)))
                                sort-specs))))

(defun lisp-identifier-character? (c)
  (and (or (identifier-character? c)
           (find c ".:="))
       t))

(defrule lisp-identifier (and (lisp-identifier-character? character)
                         (* (or decimal-digit
                                (lisp-identifier-character? character))))
  (:function text))

(defrule function-of-vars (and "Lisp:("
                               lisp-identifier
                               (+  (and whitespace var-identifier))
                               ")")

  (:destructure (prefix fn-name var-names postfix)
    (declare (ignore prefix postfix))
    (make-instance 'function-term%
                   :symbol (with-input-from-string (s fn-name)
                             (read s))
                   :var-names (mapcar #'(lambda (v)
                                          (name :var (second v)))
                                      var-names))))

(defrule rule-declaration (and (? rule-label)
                               (? (*  var-declaration))
                               term
                               (? whitespace) "⇒" (? whitespace)
                               (or function-of-vars term)
                               (? condition-clause))
  (:destructure (label vars pattern ws1 arrow ws2 replacement condition)
    (declare (ignore ws1 ws2 arrow))
    (make-instance 'rule-declaration
                   :label label
                   :vars vars
                   :pattern pattern
                   :condition condition
                   :replacement replacement)))

(def-parser-function rule-declaration)

(defrule equation-declaration (and (? equation-label)
                                   (? (* var-declaration))
                                   term
                                   (? whitespace) "=" (? whitespace)
                                   term
                                   (? condition-clause))
  (:destructure (label vars left ws1 arrow ws2 right condition)
    (declare (ignore ws1 ws2 arrow))
    (make-instance 'equation-declaration
                   :label label
                   :vars vars
                   :left-pattern left
                   :right-pattern right
                   :condition condition)))

(def-parser-function equation-declaration)


;;
;; Extract declarations from the DOM of a HTML page
;;

(defun extract-declarations (page)
  (let* ((hb-id (-> page hb:hyperbook-of hb:id-of))
         (page-id (-> page hb:id-of))
         (package "CL")
         (origin (make-instance 'origin :hyperbook hb-id :page page-id))
         (cdecls (make-instance 'context-declarations :origin (list page))))
    (labels ((parse-node (source parser-fn)
               (handler-case
                   (let ((parsed (funcall parser-fn source origin)))
                     ;; Perform normalization only for the error
                     ;; checks it includes.
                     (normalize parsed)
                     parsed)
                 (esrap:esrap-parse-error (c)
                   (setf (errors?-of cdecls) t)
                   (make-instance 'erroneous-declaration
                                  :source source
                                  :origin origin
                                  :condition c))
                 (normalization-error (c)
                   (setf (errors?-of cdecls) t)
                   (make-instance 'erroneous-declaration
                                  :source source
                                  :origin origin
                                  :condition c))))
             (process (node)
               (let ((tag (-> node plump:tag-name))
                     (text (-> node plump:text str:trim)))
                 (cond
                   ((equal tag "in-package")
                    (setf package text))
                   ((equal tag "leibniz-import")
                    (let ((origin (make-instance 'origin
                                                 :hyperbook hb-id
                                                 :page page-id))
                          (page-id* (plump:get-attribute node "page"))
                          (hb-id* (or (plump:get-attribute node "hyperbook")
                                      hb-id)))
                      (push (make-instance 'import-declaration
                                           :origin origin
                                           :hyperbook hb-id*
                                           :page page-id*)
                            (imports-of cdecls))))
                   ((equal tag "leibniz-builtin")
                    (push (parse-node text #'parse-builtin-declaration)
                          (builtins-of cdecls)))
                   ((equal tag "leibniz-sort")
                    (push (parse-node text #'parse-sort-declaration)
                          (sorts-of cdecls)))
                   ((equal tag "leibniz-subsort")
                    (push (parse-node text #'parse-subsort-declaration)
                          (subsorts-of cdecls)))
                   ((equal tag "leibniz-operator")
                    (push (parse-node text #'parse-op-declaration)
                          (ops-of cdecls)))
                   ((equal tag "leibniz-rule")
                    (push (parse-node text #'parse-rule-declaration)
                          (rules-of cdecls)))
                   ((equal tag "leibniz-equation")
                    (push (parse-node text #'parse-equation-declaration)
                          (equations-of cdecls)))
                   ((equal tag "leibniz-term")
                    (push (parse-node text #'parse-term-with-origin)
                          (leibniz:terms-of page)))                   (t nil))))
             (walk (node)
               (loop for child across (plump:children node)
                     do (when (plump:element-p child)
                          (unless (process child)
                            (walk child))))))
      (walk (hb:dom-of page))
      (macrolet ((reverse-list (symbol)
                   `(setf (,symbol cdecls)
                          (nreverse (,symbol cdecls)))))
        (reverse-list imports-of)
        (reverse-list builtins-of)
        (reverse-list sorts-of)
        (reverse-list subsorts-of)
        (reverse-list ops-of)
        (reverse-list rules-of)
        (reverse-list equations-of)))
    ;; If there are no declarations at all, return nil
    (when (or (imports-of cdecls)
              (builtins-of cdecls)
              (sorts-of cdecls)
              (subsorts-of cdecls)
              (ops-of cdecls)
              (rules-of cdecls)
              (equations-of cdecls))
      cdecls)))
