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
   (source-map :reader source-map-of :type hash-table
               :initform (make-hash-table :test #'equal))
   ;; The sort graph is also part of the signature. It is stored
   ;; nevertheless, because during context construction the sort
   ;; graph is made before the signature. If an error occurs during
   ;; signature construction, the sort graph is useful to have for
   ;; debugging.
   (sort-graph :accessor sort-graph-of :type sort-graph)
   (signature :accessor signature-of :type signature)
   (rules :accessor rules-of :type (array rule 1))
   (equations :accessor equations-of :type (array equation 1))))

(defmethod signature-of ((signature signature))
  signature)

(defmethod print-object ((context context) stream)
  (format stream "#<context ~s from ~s>"
          (-> context page-id-of)
          (-> context hyperbook-id-of)))

(defmethod views:html-representation ((context context) &optional id)
  (views:html
    (:span :id id
           (views:fmt "Context ~s "
                      (-> context page-id-of))
           (:small
            (views:fmt "from ~s"
                       (-> context hyperbook-id-of))))))

;;
;; Find a context, construct if necessary from its page
;;

(defvar *contexts* (make-hash-table :test #'equal))

(defun context-exists? (hyperbook-id page-id)
  (and (gethash (cons hyperbook-id page-id) *contexts*)
       t))

(defun find-context (hyperbook-id page-id)
  (let ((context (gethash (cons hyperbook-id page-id) *contexts*)))
    (cond
      ((eq context :under-construction)
       (remhash (cons hyperbook-id page-id) *contexts*)
       (error "Circular import of ~s/~s" hyperbook-id page-id))
      (context context)
      (t (make-context-from-page hyperbook-id page-id)))))

(defun make-context-from-page (hyperbook-id page-id)
  (let* ((page (hb:find-page hyperbook-id page-id))
         (cdecls (leibniz:declarations-of page))
         (context (and cdecls
                       (not (errors?-of cdecls))
                       (make-context hyperbook-id page-id cdecls))))
    (when context
      (assign-leibniz-objects-from-context context (leibniz:page-objects-of page)))
    context))

(defun make-context (hyperbook-id page-id context-declarations)
  (setf (gethash (cons hyperbook-id page-id) *contexts*)
        :under-construction)
  (let* ((cdecls (clone-instance context-declarations))
         (context (make-instance 'context
                                 :hyperbook-id hyperbook-id
                                 :page-id page-id
                                 :declarations cdecls)))
    (push context-declarations (origin-of cdecls))
    (update-dependency-graph context)
    (normalize-declarations cdecls)
    (process-imports cdecls)
    (setf (gethash (cons hyperbook-id page-id) *contexts*)
          context)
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
    (setf (rules-of context)
          (make-rules (signature-of context) (rules-of cdecls)))
    (setf (equations-of context)
          (make-equations (signature-of context) (equations-of cdecls)))
    (make-source-map context)
    context))

(defun update-dependency-graph (context)
  (loop for import in (-> context declarations-of imports-of)
        for hb-id = (hyperbook-of import)
        for page-id = (page-of import)
        for imported-context = (find-context hb-id page-id)
        when imported-context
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
  (setf (equations-of cdecls) (mapcar #'normalize (equations-of cdecls))))

(defun process-imports (cdecls)
  (let* ((origin (-> cdecls origin-of alexandria:lastcar))
         (origin-hb-id (and (typep origin 'leibniz:leibniz-html-page)
                            (some-> origin hb:hyperbook-of hb:id-of)))
         (origin-page-id (and (typep origin 'leibniz:leibniz-html-page)
                              (some-> origin hb:id-of))))
    (loop for import in (-> cdecls imports-of)
          for hb-id = (hyperbook-of import)
          for page-id = (page-of import)
          for imported-context = (find-context hb-id page-id)
          for import-cdecls = (and imported-context
                                   (declarations-of imported-context))
          when import-cdecls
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
               (loop for equation in (equations-of import-cdecls)
                     do (pushnew (add-origin equation origin-hb-id origin-page-id)
                                 (equations-of cdecls)
                                 :test #'equal?))))
  (setf (imports-of cdecls) nil))

;;
;; Make context objects and derived terms accessible from a page
;;

(defclass term-in-context ()
  ((term :reader term-of :initarg :term :type term)
   (context :reader context-of :initarg :context :type context)))

(defmethod print-object ((term term-in-context) stream)
  (print-object (term-of term) stream))

(defmethod views:html-representation ((term term-in-context) &optional id)
  (views:html-representation (term-of term) id))

(defun make-source-map (context)
  (let ((cdecls (declarations-of context)))
    (loop for sort-decl in (sorts-of cdecls)
          for source = (source-of sort-decl)
          do (setf (gethash source (source-map-of context))
                   (make-instance 'sort-in-sort-graph
                                  :sort (name-of sort-decl)
                                  :sort-graph (sort-graph-of context))))
    (loop for subsort-decl in (subsorts-of cdecls)
          for source = (source-of subsort-decl)
          do (setf (gethash source (source-map-of context))
                   (make-instance 'subsort-in-sort-graph
                                  :subsort (subsort-of subsort-decl)
                                  :supersort (supersort-of subsort-decl)
                                  :sort-graph (sort-graph-of context))))
    (loop for op-decl in (ops-of cdecls)
          for source = (source-of op-decl)
          for rank = (find-rank (signature-of context)
                                (name-of op-decl)
                                (args-of op-decl))
          do (setf (gethash source (source-map-of context)) rank))
    ;; The following loops rely on the fact that make-rules and
    ;; make-equations return rules/equations in the same order as the
    ;; input declarations.
    (loop for rule-decl in (rules-of cdecls)
          for source = (source-of rule-decl)
          for rule across (rules-of context)
          do (setf (gethash source (source-map-of context)) rule))
    (loop for equation-decl in (equations-of cdecls)
          for source = (source-of equation-decl)
          for equation across (equations-of context)
          do (setf (gethash source (source-map-of context)) equation))))

(defun assign-leibniz-objects-from-context (context page-objects)
  (loop for source being the hash-key of page-objects
        using (hash-value page-object)
        if (typep page-object 'term-with-origin)
          do (setf (gethash source page-objects)
                   (handler-case
                       (make-instance 'term-in-context
                                      :term (make-term (signature-of context)
                                                       page-object)
                                      :context context)
                     (error (c) c)))
        else
          do (when-let (object (gethash source (source-map-of context)))
               (setf (gethash source page-objects) object))))

;;
;; Views
;;

(views:defview 👀sort-graph (c context)
  (-> c
    sort-graph-of
    👀sort-graph
    (views:rename :title "Sort graph" :priority 2)))

(views:defview 👀operators (c context)
  (-> c
    signature-of
    👀operators
    (views:rename :title "Operators" :priority 3)))

(views:defview 👀rules (c context)
  (when-let (rules (rules-of c))
    (-> rules
      views:👀items
      (views:rename :title "Rules" :priority 4))))

(views:defview 👀equations (c context)
  (when-let (equations (equations-of c))
    (-> equations
      views:👀items
      (views:rename :title "Equations" :priority 5))))

(views:defview 👀page (c context)
  (let ((origin (-> c declarations-of origin-of alexandria:lastcar)))
    (when (typep origin 'leibniz:leibniz-html-page)
      (-> (views:👀content origin)
        (views:rename :title "Page" :priority 6)))))

(views:defview 👀term (t-i-c term-in-context)
  (views:html-view :title "Term" :priority 1
    (views:html
      (:table (term-with-children (term-of t-i-c) t-i-c 0)))))

(defgeneric term-with-children (term context indent))

(defmethod term-with-children ((term term) t-i-c indent)
  (row-for-term term t-i-c indent))

(defmethod term-with-children ((term op-term) t-i-c indent)
  (row-for-term term t-i-c indent)
  (when-let (args (args-of term))
    (views:html
      (:tr
       (:td)
       (:td (:span :style (format nil "margin-left: ~dem;" (* 2 (1+ indent)))
                   (views:object-ref (op-name-of term)))))
      (loop for arg in args
            do (term-with-children arg
                                   (make-instance 'term-in-context
                                                  :term arg
                                                  :context (context-of t-i-c))
                                   (1+ indent))))))

(defun row-for-term (term t-i-c indent)
  (views:html
    (:tr
     (:td (loop for sort in (sorts-of term)
                do (views:object-ref sort)))
     (:td (:span :style (format nil "margin-left: ~dem;" (1+ (* 2 indent)))
                 (views:object-ref t-i-c))))))
