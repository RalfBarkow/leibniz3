;;;; Page contexts
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.pages)

;;
;; Page contexts are contexts defined by a HTML page. They
;; have unique identifiers (hyperbook-id plus page-id) and
;; can import other page contexts.
;;

(defclass page-context (context)
  ((page-ref :reader page-ref-of :type hb:page-ref :initarg :page-ref)
   (declarations :reader declarations-of :type context-declarations
                 :initarg :declarations)
   (dependencies :accessor dependencies-of :type list :initform nil)
   (dependees :accessor dependees-of :type list :initform nil)
   (source-map :reader source-map-of :type hash-table
               :initform (make-hash-table :test #'equal))))

(defmethod hb:hyperbook-id-of ((context page-context))
  (-> context page-ref-of hb:hyperbook-id-of))

(defmethod hb:page-id-of ((context page-context))
  (-> context page-ref-of hb:page-id-of))

(defmethod print-object ((context page-context) stream)
  (format stream "#<context ~s from ~s>"
          (-> context hb:page-id-of)
          (-> context hb:hyperbook-id-of)))

(defmethod views:html-representation ((context page-context) &optional id)
  (views:html
    (:span :id id
           (views:fmt "Context ~s "
                      (-> context hb:page-id-of))
           (:small
            (views:fmt "from ~s"
                       (-> context hb:hyperbook-id-of))))))

;;
;; Find a page context, construct if necessary from its page.
;;

;; The keys to the hash tables are of type hb:page-ref,
;; which is a structure. Hence comparison by equalp.
(defvar *page-contexts* (make-hash-table :test #'equalp))
(defvar *page-context-errors* (make-hash-table :test #'equalp))

(defgeneric context-exists? (page-or-ref))

(defmethod context-exists? ((page-ref hb:page-ref))
  (and (gethash page-ref *page-contexts*)
       t))

(defmethod context-exists? ((page hb:page))
  (context-exists? (hb:ref-of page)))

(defgeneric find-context (page-or-ref))

(defmethod find-context ((page-ref hb:page-ref))
  (let ((context (gethash page-ref *page-contexts*)))
    (cond
      ((eq context :under-construction)
       (remhash page-ref *page-contexts*)
       (error "Circular import of ~s/~s"
              (hb:hyperbook-id-of page-ref)
              (hb:page-id-of page-ref)))
      (context context)
      (t (make-page-context page-ref)))))

(defmethod find-context ((page hb:page))
  (find-context (hb:ref-of page)))

(defgeneric find-context-error (page-or-ref))

(defmethod find-context-error ((page-ref hb:page-ref))
  (gethash page-ref *page-context-errors*))

(defmethod find-context-error ((page hb:page))
  (find-context-error (hb:ref-of page)))

(defun make-page-context (page-ref)
  (let* ((page (hb:find-page (hb:hyperbook-id-of page-ref) (hb:page-id-of page-ref)))
         (cdecls (clone-instance (declarations-of page))))
    (when (errors?-of cdecls)
      (return-from make-page-context nil))
    ;; Prepare the final set of declarations
    (push (declarations-of page) (origin-of cdecls))
    (normalize-declarations cdecls)
    (setf (gethash page-ref *page-contexts*)
          :under-construction)
    (remhash page-ref *page-context-errors*)
    (process-imports cdecls)
    ;; Make the plain context
    (let ((context (views:result-or-condition (make-context cdecls))))
      (cond
        ((typep context 'context)
         ;; Extend to page context
         (change-class context 'page-context
                       :page-ref page-ref
                       :declarations cdecls)
         (update-dependency-graph context)
         (setf (gethash page-ref *page-contexts*)
               context)
         ;; Update the links from objects in the page
         (make-source-map context)
         (assign-leibniz-objects-from-context
          context (page-objects-of page)))
        (t ;; condition or condition-with-backtrace
         (setf (gethash page-ref *page-context-errors*)
               context)
         (remhash page-ref *page-contexts*)))
      context)))

(defun update-dependency-graph (context)
  (loop for import in (-> context declarations-of imports-of)
        for page-ref = (page-ref-of import)
        for imported-context = (find-context page-ref)
        when imported-context
          do (pushnew imported-context (dependencies-of context))
             (pushnew context (dependees-of imported-context))))

(defgeneric forget-context (page-or-ref))

(defmethod forget-context ((page-ref hb:page-ref))
  (when-let (context (gethash page-ref *page-contexts*))
    (remhash page-ref *page-contexts*)
    (unless (eq context :under-construction)
      (loop for dependency in (dependencies-of context)
            do (setf (dependees-of dependency)
                     (delete context (dependees-of dependency))))
      (loop for dependee in (dependees-of context)
            do (forget-context (page-ref-of dependee)))))
  (remhash page-ref *page-context-errors*))

(defmethod forget-context ((page hb:page))
  (forget-context (hb:ref-of page)))

(defun normalize-declarations (cdecls)
  (setf (rules-of cdecls) (mapcar #'normalize (rules-of cdecls)))
  (setf (equations-of cdecls) (mapcar #'normalize (equations-of cdecls))))

(defun process-imports (cdecls)
  (let* ((origin (-> cdecls origin-of alexandria:lastcar))
         (origin-page-ref (and (typep origin 'leibniz-html-page)
                               (some-> origin hb:ref-of))))
    (loop for import in (-> cdecls imports-of)
          for page-ref = (page-ref-of import)
          for imported-context = (find-context page-ref)
          for import-cdecls = (and imported-context
                                   (declarations-of imported-context))
          when import-cdecls
            do (loop for builtin in (builtins-of import-cdecls)
                     do (pushnew (add-origin builtin origin-page-ref)
                                 (builtins-of cdecls)
                                 :test #'equal?))
               (loop for sort in (sorts-of import-cdecls)
                     do (pushnew (add-origin sort origin-page-ref)
                                 (sorts-of cdecls)
                                 :test #'equal?))
               (loop for subsort in (subsorts-of import-cdecls)
                     do (pushnew (add-origin subsort origin-page-ref)
                                 (subsorts-of cdecls)
                                 :test #'equal?))
               (loop for op in (ops-of import-cdecls)
                     do (pushnew (add-origin op origin-page-ref)
                                 (ops-of cdecls)
                                 :test #'equal?))
               (loop for rule in (rules-of import-cdecls)
                     do (pushnew (add-origin rule origin-page-ref)
                                 (rules-of cdecls)
                                 :test #'equal?))
               (loop for equation in (equations-of import-cdecls)
                     do (pushnew (add-origin equation origin-page-ref)
                                 (equations-of cdecls)
                                 :test #'equal?))))
  (setf (imports-of cdecls) nil))

;;
;; Make context objects and derived terms accessible from a page
;;

(defun make-source-map (context)
  (let ((cdecls (declarations-of context)))
    (loop for sort-decl in (sorts-of cdecls)
          for source = (source-of sort-decl)
          do (setf (gethash source (source-map-of context))
                   (sort context (name-of sort-decl))))
    (loop for subsort-decl in (subsorts-of cdecls)
          for source = (source-of subsort-decl)
          do (setf (gethash source (source-map-of context))
                   (make-instance 'subsort
                                  :subsort (sort context
                                                 (subsort-of
                                                  subsort-decl))
                                  :supersort (sort context
                                                   (supersort-of
                                                    subsort-decl)))))
    (loop for op-decl in (ops-of cdecls)
          for source = (source-of op-decl)
          for rank = (find-rank context
                                (name-of op-decl)
                                (loop for sn in (args-of op-decl)
                                      collect (sort context sn)))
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
        if (typep page-object 'term#-with-origin)
          do (setf (gethash source page-objects)
                   (handler-case
                       (make-term context page-object)
                     (error (c) c)))
        else
          do (when-let (object (gethash source (source-map-of context)))
               (setf (gethash source page-objects) object))))

;;
;; Views
;;

(views:defview 👀page (c page-context)
  (let ((origin (-> c declarations-of origin-of alexandria:lastcar)))
    (when (typep origin 'leibniz-html-page)
      (-> (views:👀content origin)
        (views:rename :title "Page" :priority 6)))))
