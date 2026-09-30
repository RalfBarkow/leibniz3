;;;; Term rewriting
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.rewriting)

;;
;; Full reduction
;;

(defun reduce-term (context term)
  (loop for current = term then next
        for next = (rewrite-leftmost-innermost context current)
        when (equal? current next)
          return current))

;;
;; Rewrite once recursively
;;

(defgeneric rewrite-leftmost-innermost (context term))

(defmethod rewrite-leftmost-innermost (context (term term))
  (rewrite-term context term))

(defmethod rewrite-leftmost-innermost (context (term op-term))
  (let* ((r-args (mapcar #'(lambda (a)
                             (reduce-term context a))
                         (args-of term)))
         (r-term (make-term* (signature-of context)
                             (op-name-of term)
                             r-args)))
    (rewrite-term context r-term)))

;;
;; Single rewrite
;;

(defun rewrite-term (context term)
  (loop for rule across (rules-of context)
        do (multiple-value-bind (new-term rewritten?)
               (apply-rule context rule term)
             (when rewritten?
               (return new-term)))
        finally (return term)))

;;
;; Application of a single rule
;;

(defun match-rule (rule term)
  (match-term (-> rule signature-of sort-graph-of)
              (-> rule pattern-of)
              term))

(defun match-rule-and-check-condition (context rule term)
  (if-let (bindings (match-rule rule term))
    (if-let (condition (condition-of rule))
      (let* ((c (substitute-vars (signature-of rule) condition bindings))
             (rc (leibniz.rewriting:reduce-term context c)))
        (values bindings (equal? rc (leibniz.truth:term-true))))
      (values bindings t))
    (values nil nil)))

(defun apply-rule (context rule term)
  (multiple-value-bind (bindings condition?)
      (match-rule-and-check-condition context rule term)
    (cond
     ;; Term doesn't match.
     ((not bindings) (values term nil))
     ;; Condition doesn't reduce to "true".
     ((not condition?) (values term nil))
     ;; Rule defined by a Lisp function.
     ((typep (replacement-of rule) 'term-function)
      (if-let (result (apply-function (signature-of rule) (replacement-of rule) bindings))
        (values result t)
        (values  term nil)))
     ;; Standard rule with replacement pattern.
     (t (values (substitute-vars (signature-of rule) (replacement-of rule) bindings)
                t)))))

(defun apply-function (signature fn bindings)
  (let ((args (mapcar #'(lambda (vn)
                          (let ((term (gethash vn bindings)))
                            (and term
                                 (typep term 'literal-term)
                                 (value-of term))))
                      (var-names-of fn))))
    ;; Apply function only if all args are literal terms.
    (when (every #'identity args)
      (make-return-value signature
                         (apply (symbol-of fn) args)))))

(defun make-return-value (signature fn-return-value)
  (case fn-return-value
    ((nil) (leibniz.truth:term-false))
    ((t) (leibniz.truth:term-true))
    (otherwise (make-literal-term signature fn-return-value))))

