;;;; Preprocessing declarations before context construction
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.declarations)

;;
;; Preprocessing involves:
;;  - processing imports
;;  - deduplication
;;  - normalizing rule and axiom declarations
;;

(defun preprocess-declarations (cdecls)
  (let ((preprocessed (copy-context-declarations cdecls)))
    (setf (context-declarations-rules preprocessed)
          (mapcar #'normalize (context-declarations-rules cdecls)))
    (setf (context-declarations-axioms preprocessed)
          (mapcar #'normalize (context-declarations-axioms cdecls)))
    preprocessed))

(defgeneric normalize (decl))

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
    (let ((vars* (-> (append (car pattern*)
                             (car condition*)
                             (car replacement*)
                             (-> rule rule-declaration-var-declarations))
                   normalize-var-decls)))
      (cond
        ((not (vars-consistent? vars*))
         (make-erroneous-declaration
          :condition (make-condition 'inconsistent-var-declarations
                                     :origin (-> rule rule-declaration-origin)
                                     :source (-> rule rule-declaration-source)
                                     :var-declarations vars*)))
        ((find-undeclared-var vars*)
         (make-erroneous-declaration
          :condition (make-condition 'missing-var-declaration
                                     :origin (-> rule rule-declaration-origin)
                                     :source (-> rule rule-declaration-source)
                                     :var-name (-> (find-undeclared-var vars*)
                                                 var-term-name))))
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
    (let ((vars* (-> (append (car left-pattern*)
                             (car right-pattern*)
                             (car condition*)
                             (-> axiom axiom-declaration-var-declarations))
                   normalize-var-decls)))
      (cond
        ((not (vars-consistent? vars*))
         (make-erroneous-declaration
          :condition (make-condition 'inconsistent-var-declarations
                                     :origin (-> axiom axiom-declaration-origin)
                                     :source (-> axiom axiom-declaration-source)
                                     :var-declarations vars*)))
        ((find-undeclared-var vars*)
         (make-erroneous-declaration
          :condition (make-condition 'missing-var-declaration
                                     :origin (-> axiom axiom-declaration-origin)
                                     :source (-> axiom axiom-declaration-source)
                                     :var-name (-> (find-undeclared-var vars*)
                                                 var-term-name))))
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
  ;; Sort alphabetically by var name and put vats without
  ;; declarations before their declarations.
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
                           (-> n2 identifier-of))))))
  ;; Deduplicate and remove declaration-less var terms if followed
  ;; by a declaration with the same name. Remaining declaration-less
  ;; terms are an error that will be checked for later.
  (loop for vs on var-decls
        for v = (car vs)
        for v-next = (cadr vs)
        unless (and v-next
                    (eq (-> v var-term-name)
                        (-> v-next var-term-name))
                    (or (eq (-> v var-term-sort)
                            (-> v-next var-term-sort))
                        (null (-> v var-term-sort))))
          collect v))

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

(define-condition inconsistent-var-declarations ()
  ((var-declarations :initarg :var-declarations :type list)))

(define-condition missing-var-declaration ()
  ((var-name :initarg :var-name :type var-name)))
