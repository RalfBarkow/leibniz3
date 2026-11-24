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
  ((hyperbook-id :reader hyperbook-id-of :type string :initarg :hyperbook-id)
   (page-id :reader page-id-of :type string :initarg :page-id)
   (declarations :reader declarations-of :type context-declarations
                 :initarg :declarations)
   (dependencies :accessor dependencies-of :type list :initform nil)
   (dependees :accessor dependees-of :type list :initform nil)
   (source-map :reader source-map-of :type hash-table
               :initform (make-hash-table :test #'equal))))

(defmethod print-object ((context page-context) stream)
  (format stream "#<context ~s from ~s>"
          (-> context page-id-of)
          (-> context hyperbook-id-of)))

(defmethod views:html-representation ((context page-context) &optional id)
  (views:html
    (:span :id id
           (views:fmt "Context ~s "
                      (-> context page-id-of))
           (:small
            (views:fmt "from ~s"
                       (-> context hyperbook-id-of))))))

;;
;; Find a page context, construct if necessary from its page
;;

(defvar *page-contexts* (make-hash-table :test #'equal))
(defvar *page-context-errors* (make-hash-table :test #'equal))

(defun context-exists? (hyperbook-id page-id)
  (and (gethash (cons hyperbook-id page-id) *page-contexts*)
       t))

(defun find-context (hyperbook-id page-id)
  (let ((context (gethash (cons hyperbook-id page-id) *page-contexts*)))
    (cond
      ((eq context :under-construction)
       (remhash (cons hyperbook-id page-id) *page-contexts*)
       (error "Circular import of ~s/~s" hyperbook-id page-id))
      (context context)
      (t (make-page-context hyperbook-id page-id)))))

(defun find-context-error (hyperbook-id page-id)
  (gethash (cons hyperbook-id page-id) *page-context-errors*))

(defun make-page-context (hyperbook-id page-id)
  (let* ((page (hb:find-page hyperbook-id page-id))
         (cdecls (clone-instance (declarations-of page))))
    (when (errors?-of cdecls)
      (return-from make-page-context nil))
    ;; Prepare the final set of declarations
    (push (declarations-of page) (origin-of cdecls))
    (normalize-declarations cdecls)
    (setf (gethash (cons hyperbook-id page-id) *page-contexts*)
          :under-construction)
    (remhash (cons hyperbook-id page-id) *page-context-errors*)
    (process-imports cdecls)
    ;; Make the plain context
    (let ((context (views:result-or-condition (make-context cdecls))))
      (cond
        ((typep context 'context)
         ;; Extend to page context
         (change-class context 'page-context
                       :hyperbook-id hyperbook-id
                       :page-id page-id
                       :declarations cdecls)
         (update-dependency-graph context)
         (setf (gethash (cons hyperbook-id page-id) *page-contexts*)
               context)
         ;; Update the links from objects in the page
         (make-source-map context)
         (assign-leibniz-objects-from-context
          context (page-objects-of page)))
        (t ;; condition or condition-with-backtrace
         (setf (gethash (cons hyperbook-id page-id) *page-context-errors*)
               context)
         (remhash (cons hyperbook-id page-id) *page-contexts*)))
      context)))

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
                                *page-contexts*))
    (remhash (cons hyperbook-id page-id)
             *page-contexts*)
    (unless (eq context :under-construction)
      (loop for dependency in (dependencies-of context)
            do (setf (dependees-of dependency)
                     (delete context (dependees-of dependency))))
      (loop for dependee in (dependees-of context)
            do (forget-context (hyperbook-id-of dependee) (page-id-of dependee)))))
  (remhash (cons hyperbook-id page-id)
           *page-context-errors*))

(defun normalize-declarations (cdecls)
  (setf (rules-of cdecls) (mapcar #'normalize (rules-of cdecls)))
  (setf (equations-of cdecls) (mapcar #'normalize (equations-of cdecls))))

(defun process-imports (cdecls)
  (let* ((origin (-> cdecls origin-of alexandria:lastcar))
         (origin-hb-id (and (typep origin 'leibniz-html-page)
                            (some-> origin hb:hyperbook-of hb:id-of)))
         (origin-page-id (and (typep origin 'leibniz-html-page)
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
