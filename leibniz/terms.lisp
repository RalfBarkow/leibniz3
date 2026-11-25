;;;; Terms
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.terms)

;;
;; All terms keep a reference to their context/signature and
;; a list of their sorts. Specific term subclasses add
;; other required information.
;;

;; The term base class

(defclass term ()
  ((context :reader context-of :initarg :context :type signature)
   (sorts :reader sorts-of :initarg :sorts :type list)))

(defgeneric children (term)
  (:method ((term term))
    nil))

;; Operator-based terms

(defclass op-term (term)
  ((op-name :reader op-name-of :initarg :op-name :type op-name)
   (args :reader args-of :initarg :args :type list)))

(defmethod equal? ((a op-term) (b op-term))
  (and (eq (context-of a) (context-of b))
       (eq (op-name-of a) (op-name-of b))
       (equal? (args-of a) (args-of b))))

(defmethod op-name ((term op-term))
  (op-name-of term))

(defmethod children ((term op-term))
  (args-of term))

(defmethod print-object ((term op-term) stream)
  (print-leibniz-syntax term stream))

(defmethod print-leibniz-syntax ((term op-term) stream)
  (loop for item in (syntax-items (op-name-of term) (args-of term))
        do (print-leibniz-syntax item stream)))

;; Variable terms

(defclass var-term (term)
  ((var-name :reader var-name-of :initarg :var-name :type var-name)))

(defmethod equal? ((a var-term) (b var-term))
  (and (eq (context-of a) (context-of b))
       (eq (var-name-of a) (var-name-of b))))

(defmethod op-name ((term var-term))
  nil)

(defmethod print-object ((term var-term) stream)
  (print-leibniz-syntax term stream))

(defmethod print-leibniz-syntax ((term var-term) stream)
  (print-leibniz-syntax (var-name-of term) stream))

;; Literal terms

(defclass literal-term (term)
  ((value :reader value-of :initarg :value :type (or number string))))

(defmethod equal? ((a literal-term) (b literal-term))
  (and (eq (context-of a) (context-of b))
       (equal? (value-of a) (value-of b))))

(defmethod op-name ((term literal-term))
  nil)

(defmethod print-object ((term literal-term) stream)
  (print-leibniz-syntax term stream))

(defmethod print-leibniz-syntax ((term literal-term) stream)
  (print-leibniz-syntax (value-of term) stream))

;; Make op terms from op names and args

(defun make-op-term (signature op-name args)
  (let* ((sorts (lookup-sorts signature op-name (mapcar #'sorts-of args))))
    (make-instance 'op-term
                   :context signature
                   :op-name op-name
                   :args args
                   :sorts sorts)))

;; Make literal term from value

(defun make-literal-term (signature value)
  (make-instance 'literal-term
                 :context signature
                 :value value
                 :sorts (lookup-literal-sorts signature value)))

(defun is-literal? (term)
  (typep term 'literal-term))

;; Make terms from declarations and signatures

(defgeneric make-term (signature term# &optional vars))

(defmethod make-term (signature (term# op-term#)
                      &optional (vars (make-hash-table :test #'eq)))
  (let* ((op-name (op-name-of term#))
         (args (mapcar #'(lambda (arg#)
                           (make-term signature arg# vars))
                       (args-of term#))))
    (make-op-term signature op-name args)))

(defmethod make-term (signature (term# var-term#)
                      &optional (vars (make-hash-table :test #'eq)))
  (let* ((name (var-name-of term#))
         (sorts-from-term# (mapcar #'(lambda (sn)
                                       (sort signature sn))
                                   (sorts-of term#)))
         (sorts-from-environment (gethash name vars)))
    (when (some #'null sorts-from-term#)
      (error 'unknown-sort :sort-names (sorts-of term#)))
    (when (and sorts-from-term#
               sorts-from-environment
               (not (equal? sorts-from-term#
                            sorts-from-environment)))
      (error 'inconsistent-sorts
             :var term#
             :environment vars))
    (let ((sorts (or sorts-from-term#
                     sorts-from-environment)))
      (setf (gethash name vars) sorts)
      (make-instance 'var-term
                     :context signature
                     :var-name name
                     :sorts sorts))))

(defmethod make-term (signature (term# literal-term#)
                      &optional vars)
  (declare (ignore vars))
  (make-instance 'literal-term
                 :context signature
                 :value (value-of term#)
                 :sorts (lookup-literal-sorts signature (value-of term#))))

(defmethod make-term (signature (term term#-with-origin)
                       &optional (vars (make-hash-table :test #'eq)))
  (make-term signature (term-of term) vars))

(define-condition unknown-sort (error)
  ((sort-names :reader sort-names-of :initarg :sort-names :type list)))

(define-condition inconsistent-sorts (error)
  ((var :reader var-of :initarg :var :type var-term)
   (environment :reader environment-of :initarg :environment :type hash-table)))

;;
;; Make a term declaration from a term
;;

(defgeneric term-declaration (term))

(defmethod term-declaration ((term op-term))
  (make-instance 'op-term#
                 :op-name (op-name-of term)
                 :args (mapcar #'term-declaration (args-of term))))

(defmethod term-declaration ((term var-term))
  (make-instance 'var-term#
                 :var-name (var-name-of term)
                 :sorts (mapcar #'name-of (sorts-of term))))

(defmethod term-declaration ((term literal-term))
  (make-instance 'literal-term#
                 :value (value-of term)))

;;
;; Matching a term to a pattern
;;

(defgeneric match-term (pattern term))

(defmethod match-term ((pattern term) (term term))
  (equal? pattern term))

(defmethod match-term ((pattern op-term) (term op-term))
  (and (eq (context-of pattern) (context-of term))
       (eq (op-name-of pattern) (op-name-of term))
       (= (length (args-of pattern)) (length (args-of term)))
       (or (null (args-of pattern))
           (loop for arg-p in (args-of pattern)
                 for arg-t in (args-of term)
                 for m-p-t = (match-term arg-p arg-t)
                 for m = m-p-t then (combine-matches m m-p-t)
                 finally (return m)))))

(defmethod match-term ((var var-term) (term term))
  (loop for sort-v in (sorts-of var)
        unless (some #'(lambda (sort-t)
                         (is-subsort? sort-t sort-v))
                     (sorts-of term))
          do (return-from match-term nil))
  (dict #'eq (var-name-of var) term))

(defgeneric combine-matches (m-p m-t))

(defmethod combine-matches ((m-p null) (m-t t))
  nil)

(defmethod combine-matches ((m-p t) (m-t null))
  nil)

(defmethod combine-matches ((m-p hash-table) (m-t (eql t)))
  m-p)

(defmethod combine-matches ((m-p (eql t)) (m-t hash-table))
  m-t)

(defmethod combine-matches ((m-p (eql t)) (m-t (eql t)))
  t)

(defmethod combine-matches ((m-p hash-table) (m-t hash-table))
  (let ((m (alexandria:copy-hash-table m-p)))
    (loop for name being the hash-key in m-t
          using (hash-value value-b)
          for value-a = (gethash name m)
          when (and value-a
                    (not (equal? value-a value-b)))
            return nil
          unless value-a
            do (setf (gethash name m) value-b))
    m))

;;
;; Substituting variables in a pattern
;;

(defgeneric substitute-vars (pattern bindings))

(defmethod substitute-vars ((pattern t) (bindings (eql t)))
  (declare (ignore bindings))
  pattern)

(defmethod substitute-vars ((pattern op-term) (bindings hash-table))
  (make-op-term (context-of pattern)
                (op-name-of pattern)
                (mapcar #'(lambda (arg)
                            (substitute-vars arg bindings))
                        (args-of pattern))))

(defmethod substitute-vars ((pattern var-term) (bindings hash-table))
  (let* ((name (var-name-of pattern))
         (value (gethash name bindings)))
    (or value pattern)))

(defmethod substitute-vars ((pattern literal-term) (bindings hash-table))
  (declare (ignore bindings))
  pattern)

;;
;; HTML representations for terms
;;

(defgeneric html-representation* (item))

(defmethod html-representation* ((item t))
  (views:html-representation item))

(defmethod views:html-representation ((term term) &optional id)
  (let ((*vars-declared* nil))
    (if id
        (views:html
          (:span :id id
                 (html-representation* term)))
        (html-representation* term))))

(defmethod html-representation* ((term op-term))
  (views:html
    (:span :class "avoid-break"
           (loop for item in (syntax-items (op-name-of term) (args-of term))
                 do (views:html
                      (html-representation* item))))))

(defmethod html-representation* ((term var-term))
  (views:html-representation (var-name-of term))
  (unless (find (var-name-of term) *vars-declared*)
    (when-let (sorts (some-> term sorts-of))
      (loop for sort in sorts
            do (views:html
                 (views:esc ":")
                 (views:html-representation sort))))
    (pushnew (var-name-of term) *vars-declared*)))

(defmethod html-representation* ((term literal-term))
  (let ((value-str (with-output-to-string (s)
                     (print-leibniz-syntax (value-of term) s))))
    (views:html
      (:span :class "literal avoid-break" (views:esc value-str)))))

;;
;; Views
;;

(views:defview 👀tree (term term)
  (views:html-view :title "Term" :priority 1
    (views:html
      (:table (term-with-children term 0)))))

(views:defview 👀normal-form (term term)
  (views:html-view :title "Normal form" :priority 2
    (views:html
      (:table (term-with-children (leibniz.rewriting:reduce-term term) 0)))))

(defgeneric term-with-children (term indent))

(defmethod term-with-children ((term term) indent)
  (row-for-term term indent))

(defmethod term-with-children ((term op-term) indent)
  (row-for-term term indent)
  (when-let (args (args-of term))
    (let* ((rank (lookup-rank (context-of term)
                              (op-name-of term)
                              (mapcar #'sorts-of args)))
           (link (if (arity-contains-kind? (arity-of rank))
                     (op-of rank)
                     rank)))
      (views:html
        (:tr
         (:td)
         (:td (:span :style (format nil "margin-left: ~dem;" (* 2 (1+ indent)))
                     (views:object-ref link))))
        (loop for arg in args
              do (term-with-children arg (1+ indent)))))))

(defun row-for-term (term indent)
  (views:html
    (:tr
     (:td (loop for sort in (sorts-of term)
                do (views:object-ref sort)))
     (:td (:span :style (format nil "margin-left: ~dem;" (1+ (* 2 indent)))
                 (views:object-ref term))))))

(views:defview 👀matching-rules (term term)
  (views:html-view :title "Matching rules" :priority 3
    (views:html-table
     (leibniz.rewriting:matching-rules term)
     :columns '("Rule" "Match" "Condition")
     :display (list #'first
                    #'(lambda (r-m-c)
                        (let ((match (second r-m-c)))
                          (typecase match
                            (hash-table
                             (str:join ", "
                                       (loop for name being the hash-keys of match
                                               using (hash-value value)
                                             collect (format nil "~a ⇒ ~a"
                                                             name value))))
                            (t t))))
                    #'(lambda (r-m-c)
                        (if (condition-of (first r-m-c))
                            (third r-m-c)
                            "")))
     :inspect-items :by-column)))
