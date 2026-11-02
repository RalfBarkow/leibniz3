;;;; Normalization of declarations
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.declarations)

;;
;; Normalization is performed only for rules and equations. It involves:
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
                     pattern-of
                     extract-var-terms))
         (condition* (some-> rule
                       condition-of
                       extract-var-terms))
         (replacement* (-> rule
                         replacement-of
                         extract-var-terms)))
    (let* ((pattern-vars (normalize-var-decls (car pattern*)))
           (condition-vars (normalize-var-decls (car condition*)))
           (replacement-vars (normalize-var-decls (car replacement*)))
           (vars* (normalize-var-decls
                   ;; The last argument of append can be modified
                   ;; by the sort operation in normalize-var-decls!
                   (append (-> rule vars-of)
                           pattern-vars
                           condition-vars
                           replacement-vars)))
           (undefined-condition-vars
             (set-difference (mapcar #'var-name-of condition-vars)
                             (mapcar #'var-name-of pattern-vars)))
           (undefined-replacement-vars
             (set-difference (mapcar #'var-name-of replacement-vars)
                             (mapcar #'var-name-of pattern-vars))))
      (cond
        ((not (vars-consistent? vars*))
         (error 'inconsistent-var-declarations
                :origin (-> rule origin-of)
                :source (-> rule source-of)
                :vars vars*))
        ((find-undeclared-var vars*)
         (error 'missing-var-declaration
                :origin (-> rule origin-of)
                :source (-> rule source-of)
                :var-name (-> (find-undeclared-var vars*)
                            var-name-of)))
        (undefined-condition-vars
         (error 'vars-in-condition-not-in-pattern
                :origin (-> rule origin-of)
                :source (-> rule source-of)
                :vars undefined-condition-vars)) 
        (undefined-replacement-vars
         (error 'vars-in-replacement-not-in-pattern
                :origin (-> rule origin-of)
                :source (-> rule source-of)
                :vars undefined-replacement-vars))
        (t
         (make-instance 'rule-declaration
                        :origin (-> rule origin-of)
                        :source (-> rule source-of)
                        :label (-> rule label-of)
                        :vars vars*
                        :pattern (cdr pattern*)
                        :condition (cdr condition*)
                        :replacement (cdr replacement*)))))))

(defmethod normalize ((equation equation-declaration))
  (let* ((left-pattern* (-> equation
                          left-pattern-of
                          extract-var-terms))
         (right-pattern* (-> equation
                           right-pattern-of
                           extract-var-terms))
         (condition* (some-> equation
                       condition-of
                       extract-var-terms)))
    (let* ((left-pattern-vars (normalize-var-decls (car left-pattern*)))
           (right-pattern-vars (normalize-var-decls (car right-pattern*)))
           (condition-vars (normalize-var-decls (car condition*)))
           (undefined-condition-vars
             (set-difference
              (set-difference (mapcar #'var-name-of condition-vars)
                              (mapcar #'var-name-of left-pattern-vars))
              (mapcar #'var-name-of right-pattern-vars)))
           (vars* (normalize-var-decls
                   ;; The last argument of append can be modified
                   ;; by the sort operation in normalize-var-decls!
                   (append (-> equation vars-of)
                           left-pattern-vars
                           right-pattern-vars
                           condition-vars))))
      (cond
        ((not (vars-consistent? vars*))
         (error 'inconsistent-var-declarations
                :origin (-> equation origin-of)
                :source (-> equation source-of)
                :vars vars*))
        ((find-undeclared-var vars*)
         (error 'missing-var-declaration
                :origin (-> equation origin-of)
                :source (-> equation source-of)
                :var-name (-> (find-undeclared-var vars*)
                            var-name-of)))
        (undefined-condition-vars
         (error 'vars-in-condition-not-in-pattern
                :origin (-> equation origin-of)
                :source (-> equation source-of)
                :vars undefined-condition-vars)) 
        (t
         (make-instance 'equation-declaration
                        :label (-> equation label-of)
                        :origin (-> equation origin-of)
                        :source (-> equation source-of)
                        :vars vars*
                        :left-pattern (cdr left-pattern*)
                        :right-pattern (cdr right-pattern*)
                        :condition (cdr condition*)))))))

(defun-match extract-var-terms (term)
  ((op-term# :op-name op-name :args args)
   (let ((args* (mapcar #'extract-var-terms args)))
     (cons (apply #'append (mapcar #'car args*))
           (make-instance 'op-term#
                          :op-name op-name
                          :args (mapcar #'cdr args*)))))
  ((var-term# :var-name name :sorts _)
   (cons (list term)
         (make-instance 'var-term# :var-name name)))
  ((function-term# :symbol _ :var-names names)
   (cons (mapcar #'(lambda (n)
                     (make-instance 'var-term# :var-name n))
                 names)
         term))
  ;; All other terms are literals
  (other (cons nil other)))

(defun normalize-var-decls (var-decls)
  ;; Sort alphabetically by var name and put vars without
  ;; declarations before their declarations.
  (let ((sorted-vars
          (cl:sort var-decls
                   #'(lambda (v1 v2)
                       (let ((n1 (-> v1 var-name-of))
                             (n2 (-> v2 var-name-of)))
                         (if (eq n1 n2)
                             ;; for equal names, put sorts=nil first
                             (and (null (-> v1 sorts-of))
                                  (-> v2 sorts-of))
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
                      (eq (-> v var-name-of)
                          (-> v-next var-name-of))
                      (or (null (-> v sorts-of))
                          (equal? (-> v sorts-of)
                                  (-> v-next sorts-of))))
            collect v)))

(defun vars-consistent? (var-decls)
  (loop for vs on var-decls
        for v = (car vs)
        for v-next = (cadr vs)
        ;; Test if two neighboring declarations have the same var name
        ;; but different sorts.
        when (and v-next
                  (eq (-> v var-name-of)
                      (-> v-next var-name-of))
                  (not (equal? (-> v sorts-of)
                               (-> v-next sorts-of))))
          do (return nil)
        finally (return t)))

(defun find-undeclared-var (var-decls)
  (find-if #'(lambda (v) (-> v sorts-of null)) var-decls))

(define-condition normalization-error () ())

(define-condition inconsistent-var-declarations (normalization-error)
  ((vars :initarg :vars :type list)))

(defmethod print-object ((c inconsistent-var-declarations) stream)
  (format stream "Inconsistent var declarations: ~a"
          (slot-value c 'vars)))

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
