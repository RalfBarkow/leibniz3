;;;; Term rewriting
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.rewriting)

;;
;; Full reduction
;;

(defun reduce-term (term)
  (loop for current = term then next
        for next = (rewrite-leftmost-innermost current)
        when (equal? current next)
          return current))

;;
;; Rewrite once recursively
;;

(defgeneric rewrite-leftmost-innermost (term))

(defmethod rewrite-leftmost-innermost ((term term))
  (rewrite-term term))

(defmethod rewrite-leftmost-innermost ((term op-term))
  (let* ((r-args (mapcar #'(lambda (a)
                             (reduce-term a))
                         (args-of term)))
         (r-term (make-op-term (context-of term)
                               (op-name-of term)
                               r-args)))
    (rewrite-term r-term)))

;;
;; Single rewrite
;;

(defun rewrite-term (term)
  (loop for rule across (-> term context-of rules-of)
        do (multiple-value-bind (new-term rewritten?)
               (apply-rule rule term)
             (when rewritten?
               (return new-term)))
        finally (return term)))

;;
;; Application of a single rule
;;

(defun match-rule (rule term)
  (match-term (-> rule pattern-of) term))

(defun match-rule-and-check-condition (rule term)
  (if-let (bindings (match-rule rule term))
    (if-let (condition (condition-of rule))
      (let* ((c (substitute-vars condition bindings))
             (rc (leibniz.rewriting:reduce-term c))
             (true? (and (typep rc 'op-term)
                         (eq (op-name-of rc) (name :noarg "⊤"))
                         (equal (mapcar #'name-of (sorts-of rc))
                                (list (name :sort "𝔹"))))))
        (values bindings true?))
      (values bindings t))
    (values nil nil)))

(defun matching-rules (term)
  (loop for rule across (-> term context-of rules-of)
        for match = (multiple-value-list (match-rule-and-check-condition rule term))
        when (first match)
          collect (list* rule match)))

(defun apply-rule (rule term)
  (multiple-value-bind (bindings condition?)
      (match-rule-and-check-condition rule term)
    (cond
     ;; Term doesn't match.
     ((not bindings) (values term nil))
     ;; Condition doesn't reduce to "true".
     ((not condition?) (values term nil))
     ;; Rule defined by a Lisp function.
     ((typep (replacement-of rule) 'term-function)
      (if-let (result (apply-function (replacement-of rule) bindings))
        (values result t)
        (values term nil)))
     ;; Standard rule with replacement pattern.
     (t (values (substitute-vars (replacement-of rule) bindings)
                t)))))

(defun apply-function (fn bindings)
  (let ((args (mapcar #'(lambda (vn)
                          (let ((term (gethash vn bindings)))
                            (and term
                                 (typep term 'literal-term)
                                 (value-of term))))
                      (var-names-of fn))))
    ;; Apply function only if all args are literal terms.
    (when (every #'identity args)
      (let ((fn-return-value (apply (symbol-of fn) args)))
        (case fn-return-value
          ((nil) (make-op-term (context-of fn) (name :noarg "⊥") nil))
          ((t) (make-op-term (context-of fn) (name :noarg "⊤") nil))
          (otherwise (make-literal-term (context-of fn) fn-return-value)))))))
