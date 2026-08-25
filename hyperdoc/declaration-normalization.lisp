;;;; Normalization of declarations
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.declarations)

;;
;; Normalization is performed only for rules and axioms. It involves:
;;  - extracting all var declarations from pattern terms and
;;    sorting them alphabetically
;;  - ensuring that all vars have a sort declaration
;;  - ensuring that no var has conflicting sort declarations
;;  - ensuring that conditions only contain vars that are also
;;    referenced in a pattern
;;  - ensuring that replacement terms in rules contain only vars
;;    that are also referenced in the matching pattern.
;;

(defgeneric normalize (decl)
  ;; Default: do nothing
  (:method ((decl leibniz-declaration))
    decl))

(defmethod normalize ((rule rule-declaration))
  (let* ((pattern* (-> rule
                     rule-declaration-pattern
                     extract-var-terms))
         (condition* (some-> rule
                       rule-declaration-condition
                       extract-var-terms))
         (replacement* (-> rule
                         rule-declaration-replacement
                         extract-var-terms)))
    (let* ((pattern-vars (normalize-var-decls (car pattern*)))
           (condition-vars (normalize-var-decls (car condition*)))
           (replacement-vars (normalize-var-decls (car replacement*)))
           (vars* (normalize-var-decls
                   ;; The last argument of append can be modified
                   ;; by the sort operation in normalize-var-decls!
                   (append (-> rule rule-declaration-var-declarations)
                           pattern-vars
                           condition-vars
                           replacement-vars)))
           (undefined-condition-vars
             (set-difference (mapcar #'var-term-name condition-vars)
                             (mapcar #'var-term-name pattern-vars)))
           (undefined-replacement-vars
             (set-difference (mapcar #'var-term-name replacement-vars)
                             (mapcar #'var-term-name pattern-vars))))
      (cond
        ((not (vars-consistent? vars*))
         (error 'inconsistent-var-declarations
                :origin (-> rule rule-declaration-origin)
                :source (-> rule rule-declaration-source)
                :var-declarations vars*))
        ((find-undeclared-var vars*)
         (error 'missing-var-declaration
                :origin (-> rule rule-declaration-origin)
                :source (-> rule rule-declaration-source)
                :var-name (-> (find-undeclared-var vars*)
                            var-term-name)))
        (undefined-condition-vars
         (error 'vars-in-condition-not-in-pattern
                :origin (-> rule rule-declaration-origin)
                :source (-> rule rule-declaration-source)
                :vars undefined-condition-vars)) 
        (undefined-replacement-vars
         (error 'vars-in-replacement-not-in-pattern
                :origin (-> rule rule-declaration-origin)
                :source (-> rule rule-declaration-source)
                :vars undefined-replacement-vars))
        (t
         (make-rule-declaration :origin (-> rule rule-declaration-origin)
                                :source (-> rule rule-declaration-source)
                                :label (-> rule rule-declaration-label)
                                :var-declarations vars*
                                :pattern (cdr pattern*)
                                :condition (cdr condition*)
                                :replacement (cdr replacement*)))))))

(defmethod normalize ((axiom axiom-declaration))
  (let* ((left-pattern* (-> axiom
                          axiom-declaration-left-pattern
                          extract-var-terms))
         (right-pattern* (-> axiom
                           axiom-declaration-right-pattern
                           extract-var-terms))
         (condition* (some-> axiom
                       axiom-declaration-condition
                       extract-var-terms)))
    (let* ((left-pattern-vars (normalize-var-decls (car left-pattern*)))
           (right-pattern-vars (normalize-var-decls (car right-pattern*)))
           (condition-vars (normalize-var-decls (car condition*)))
           (undefined-condition-vars
             (set-difference
              (set-difference (mapcar #'var-term-name condition-vars)
                              (mapcar #'var-term-name left-pattern-vars))
              (mapcar #'var-term-name right-pattern-vars)))
           (vars* (normalize-var-decls
                   ;; The last argument of append can be modified
                   ;; by the sort operation in normalize-var-decls!
                   (append (-> axiom axiom-declaration-var-declarations)
                           left-pattern-vars
                           right-pattern-vars
                           condition-vars))))
      (cond
        ((not (vars-consistent? vars*))
         (error 'inconsistent-var-declarations
                :origin (-> axiom axiom-declaration-origin)
                :source (-> axiom axiom-declaration-source)
                :var-declarations vars*))
        ((find-undeclared-var vars*)
         (error 'missing-var-declaration
                :origin (-> axiom axiom-declaration-origin)
                :source (-> axiom axiom-declaration-source)
                :var-name (-> (find-undeclared-var vars*)
                            var-term-name)))
        (undefined-condition-vars
         (error 'vars-in-condition-not-in-pattern
                :origin (-> axiom axiom-declaration-origin)
                :source (-> axiom axiom-declaration-source)
                :vars undefined-condition-vars)) 
        (t
         (make-axiom-declaration :origin (-> axiom axiom-declaration-origin)
                                 :source (-> axiom axiom-declaration-source)
                                 :var-declarations vars*
                                 :left-pattern (cdr left-pattern*)
                                 :right-pattern (cdr right-pattern*)
                                 :condition (cdr condition*)))))))

(defun-match extract-var-terms (term)
  ((op-term :op op :args args)
   (let ((args* (mapcar #'extract-var-terms args)))
     (cons (apply #'append (mapcar #'car args*))
           (make-op-term :op op
                         :args (mapcar #'cdr args*)))))
  ;; For (var-term :name name :sort sort), trivia says
  ;;  "Multiple candidates of the accessor function: VAR-TERM-NAME, NAME"
  ((var-term (var-term-name name) (var-term-sort _))
   (cons (list term)
         (make-var-term :name name)))
  ;; All other terms are literals
  (other (cons nil other)))

(defun normalize-var-decls (var-decls)
  ;; Sort alphabetically by var name and put vars without
  ;; declarations before their declarations.
  (let ((sorted-vars
          (sort var-decls
                #'(lambda (v1 v2)
                    (let ((n1 (-> v1 var-term-name))
                          (n2 (-> v2 var-term-name)))
                      (if (eq n1 n2)
                          ;; for equal names, put sort=nil first
                          (and (null (-> v1 var-term-sort))
                               (-> v2 var-term-sort))
                          ;; for different names, compare alphabetically
                          (string< (-> n1 identifier-of)
                                   (-> n2 identifier-of))))))))
    ;; Deduplicate and remove declaration-less var terms if followed
    ;; by a declaration with the same name. Remaining declaration-less
    ;; terms are an error that will be checked for later.
    (loop for vs on sorted-vars
          for v = (car vs)
          for v-next = (cadr vs)
          unless (and v-next
                      (eq (-> v var-term-name)
                          (-> v-next var-term-name))
                      (or (eq (-> v var-term-sort)
                              (-> v-next var-term-sort))
                          (null (-> v var-term-sort))))
            collect v)))

(defun vars-consistent? (var-decls)
  (loop for vs on var-decls
        for v = (car vs)
        for v-next = (cadr vs)
        ;; Test if two neighboring declarations have the same var name
        ;; but different sorts.
        when (and v-next
                  (eq (-> v var-term-name)
                      (-> v-next var-term-name))
                  (not (eq (-> v var-term-sort)
                           (-> v-next var-term-sort))))
          do (return nil)
        finally (return t)))

(defun find-undeclared-var (var-decls)
  (find-if #'(lambda (v) (-> v var-term-sort null)) var-decls))

(define-condition normalization-error () ())

(define-condition inconsistent-var-declarations (normalization-error)
  ((var-declarations :initarg :var-declarations :type list)))

(defmethod print-object ((c inconsistent-var-declarations) stream)
  (format stream "Inconsistent var declarations: ~a"
          (slot-value c 'var-declarations)))

(define-condition missing-var-declaration (normalization-error)
  ((var-name :initarg :var-name :type var-name)))

(defmethod print-object ((c missing-var-declaration) stream)
  (format stream "Missing sort declaration for ~a"
          (slot-value c 'var-name)))

(define-condition vars-in-condition-not-in-pattern (normalization-error)
  ((vars :initarg :vars :type list)))

(defmethod print-object ((c vars-in-condition-not-in-pattern) stream)
  (format stream "Vars in condition not defined by a pattern match: ~a"
          (slot-value c 'vars)))

(define-condition vars-in-replacement-not-in-pattern (normalization-error)
  ((vars :initarg :vars :type list)))

(defmethod print-object ((c vars-in-replacement-not-in-pattern) stream)
  (format stream "Vars in replacement term not defined by a pattern match: ~a"
          (slot-value c 'vars)))
