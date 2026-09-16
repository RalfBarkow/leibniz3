;;;; Contexts
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.contexts)

;;
;; Contexts are the basic unit of code
;;

(defclass context ()
  ((hyperbook-id :reader hyperbook-id-of :type string :initarg :hyperbook-id)
   (page-id :reader page-id-of :type string :initarg :page-id)
   (declarations :reader declarations-of :type context-declarations
                 :initarg :declarations)
   (dependencies :accessor dependencies-of :type list :initform nil)
   (dependees :accessor dependees-of :type list :initform nil)
   (sort-graph :accessor sort-graph-of :type sort-graph)
   (signature :accessor signature-of :type signature)
   (rules :accessor rules-of :type (array rule 1))
   (axioms :accessor axioms-of :type (array axiom 1))))

(defmethod print-object ((context context) stream)
  (format stream "#<context ~s from ~s>"
          (-> context page-id-of)
          (-> context hyperbook-id-of hb:find-hyperbook hb:title-of)))

(defmethod views:html-representation ((context context) &optional id)
  (views:html
    (:span :id id
           (views:fmt "Context ~s "
                      (-> context page-id-of)
                      )
           (:small
            (views:fmt "from ~s"
                       (-> context hyperbook-id-of hb:find-hyperbook hb:title-of))))))

;;
;; Find a context, construct if necessary from its page
;;

(defvar *contexts* (make-hash-table :test #'equal))

(defun find-context (hyperbook-id page-id)
  (let ((context (gethash (cons hyperbook-id page-id) *contexts*)))
    (cond
      ((eq context :under-construction)
       (remhash (cons hyperbook-id page-id) *contexts*)
       (error "Circular import of ~s/~s" hyperbook-id page-id))
      (context context)
      (t (setf (gethash (cons hyperbook-id page-id) *contexts*)
               :under-construction)
         (setf (gethash (cons hyperbook-id page-id) *contexts*)
               (make-context hyperbook-id page-id))))))

(defun make-context (hyperbook-id page-id)
  (let* ((page (hb:find-page hyperbook-id page-id))
         (cdecls (-> page
                     leibniz:declarations-of
                     clone-instance))
         (context (make-instance 'context
                                 :hyperbook-id hyperbook-id
                                 :page-id page-id
                                 :declarations cdecls)))
    (update-dependency-graph context)
    (push (-> page leibniz:declarations-of) (origin-of cdecls) )
    (normalize-declarations cdecls)
    (process-imports cdecls)
    (setf (sort-graph-of context)
          (handler-case
              (make-sort-graph (sorts-of cdecls) (subsorts-of cdecls))
            (error (c) c)))
    (when (typep (sort-graph-of context) 'error)
      (return-from make-context context))
    (setf (signature-of context)
          (handler-case
              (make-signature (sort-graph-of context)
                              (ops-of cdecls)
                              (builtins-of cdecls))
            (error (c) c)))
    (when (typep (signature-of context) 'error)
      (return-from make-context context))
    (let ((rules (make-array (length (rules-of cdecls))
                             :element-type '(or rule condition)
                             :initial-element (make-condition 'unbound-variable))))
      (loop for rule-decl in (rules-of cdecls)
            for i from 0
            for rule = (make-rule (signature-of context) rule-decl)
                       ;; (handler-case
                       ;;     (make-rule (signature-of context) rule-decl)
                       ;;   (error (c) c))
            do (setf (aref rules i) rule))
      (setf (rules-of context) rules))
    (let ((axioms (make-array (length (axioms-of cdecls))
                              :element-type '(or axiom condition)
                              :initial-element (make-condition 'unbound-variable))))
      (loop for axiom-decl in (axioms-of cdecls)
            for i from 0
            for axiom = (make-axiom (signature-of context) axiom-decl)
                        ;; (handler-case
                        ;;     (make-axiom (signature-of context) axiom-decl)
                        ;;   (error (c) c))
            do (setf (aref axioms i) axiom))
      (setf (axioms-of context) axioms))
    context))

(defun update-dependency-graph (context)
  (loop for import in (-> context declarations-of imports-of)
        for hb-id = (hyperbook-of import)
        for page-id = (page-of import)
        for imported-context = (find-context hb-id page-id)
        do (pushnew imported-context (dependencies-of context))
           (pushnew context (dependees-of imported-context))))

(defun forget-context (hyperbook-id page-id)
  (when-let (context (gethash (cons hyperbook-id page-id)
                                *contexts*))
    (remhash (cons hyperbook-id page-id)
             *contexts*)
    (unless (eq context :under-construction)
      (loop for dependency in (dependencies-of context)
            do (setf (dependees-of dependency)
                     (delete context (dependees-of dependency))))
      (loop for dependee in (dependees-of context)
            do (forget-context (hyperbook-id-of dependee) (page-id-of dependee))))))

(defun normalize-declarations (cdecls)
  (setf (rules-of cdecls) (mapcar #'normalize (rules-of cdecls)))
  (setf (axioms-of cdecls) (mapcar #'normalize (axioms-of cdecls))))

(defun process-imports (cdecls)
  (let* ((origin-page (-> cdecls origin-of alexandria:lastcar))
         (origin-hb-id (-> origin-page hb:hyperbook-of hb:id-of))
         (origin-page-id (-> origin-page hb:id-of)))
    (loop for import in (-> cdecls imports-of)
          for hb-id = (hyperbook-of import)
          for page-id = (page-of import)
          for imported-context = (find-context hb-id page-id)
          for import-cdecls = (declarations-of imported-context)
          do (loop for builtin in (builtins-of import-cdecls)
                   do (pushnew (add-origin builtin origin-hb-id origin-page-id)
                               (builtins-of cdecls)
                               :test #'equal?))
             (loop for sort in (sorts-of import-cdecls)
                   do (pushnew (add-origin sort origin-hb-id origin-page-id)
                               (sorts-of cdecls)
                               :test #'equal?))
             (loop for subsort in (subsorts-of import-cdecls)
                   do (pushnew (add-origin subsort origin-hb-id origin-page-id)
                               (subsorts-of cdecls)
                               :test #'equal?))
             (loop for op in (ops-of import-cdecls)
                   do (pushnew (add-origin op origin-hb-id origin-page-id)
                               (ops-of cdecls)
                               :test #'equal?))
             (loop for rule in (rules-of import-cdecls)
                   do (pushnew (add-origin rule origin-hb-id origin-page-id)
                               (rules-of cdecls)
                               :test #'equal?))
             (loop for axiom in (axioms-of import-cdecls)
                   do (pushnew (add-origin axiom origin-hb-id origin-page-id)
                               (axioms-of cdecls)
                               :test #'equal?))))
  (setf (imports-of cdecls) nil))

