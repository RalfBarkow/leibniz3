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
   (dependees :accessor dependees-of :type list :initform nil)))

(defmethod print-object ((context context) stream)
  (format stream "<Context ~s from ~s>"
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
                     copy-context-declarations))
         (context (make-instance 'context
                                 :hyperbook-id hyperbook-id
                                 :page-id page-id
                                 :declarations cdecls)))
    (update-dependency-graph context)
    (setf (context-declarations-origin cdecls)
          (leibniz:declarations-of page))
    (normalize-declarations cdecls)
    (process-imports cdecls)
    context))

(defun update-dependency-graph (context)
  (loop for import in (-> context declarations-of context-declarations-imports)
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
    (loop for dependency in (dependencies-of context)
          do (setf (dependees-of dependency)
                   (delete context (dependees-of dependency))))
    (loop for dependee in (dependees-of context)
          do (forget-context (hyperbook-id-of dependee) (page-id-of dependee)))))

(defun normalize-declarations (cdecls)
  (setf (context-declarations-rules cdecls)
        (mapcar #'normalize (context-declarations-rules cdecls)))
  (setf (context-declarations-axioms cdecls)
        (mapcar #'normalize (context-declarations-axioms cdecls))))

(defun process-imports (cdecls)
  (let* ((importing-origin (-> cdecls
                             ;; This should follow the origin chain to the
                             ;; end, but for now, it's always two steps.
                             context-declarations-origin
                             context-declarations-origin))
         (import-hb-id (hyperbook-of importing-origin))
         (import-page-id (page-of importing-origin)))
    (loop for import in (-> cdecls context-declarations-imports)
          for hb-id = (hyperbook-of import)
          for page-id = (page-of import)
          for imported-context = (find-context hb-id page-id)
          for import-cdecls = (declarations-of imported-context)
          do (loop for builtin in (context-declarations-builtins import-cdecls)
                   do (pushnew (add-origin builtin import-hb-id import-page-id)
                               (context-declarations-builtins cdecls)
                               :test #'equal?))
             (loop for sort in (context-declarations-sorts import-cdecls)
                   do (pushnew (add-origin sort import-hb-id import-page-id)
                               (context-declarations-sorts cdecls)
                               :test #'equal?))
             (loop for subsort in (context-declarations-subsorts import-cdecls)
                   do (pushnew (add-origin subsort import-hb-id import-page-id)
                               (context-declarations-subsorts cdecls)
                               :test #'equal?))
             (loop for op in (context-declarations-ops import-cdecls)
                   do (pushnew (add-origin op import-hb-id import-page-id)
                               (context-declarations-ops cdecls)
                               :test #'equal?))
             (loop for rule in (context-declarations-rules import-cdecls)
                   do (pushnew (add-origin rule import-hb-id import-page-id)
                               (context-declarations-rules cdecls)
                               :test #'equal?))
             (loop for axiom in (context-declarations-axioms import-cdecls)
                   do (pushnew (add-origin axiom import-hb-id import-page-id)
                               (context-declarations-axioms cdecls)
                               :test #'equal?))))
  (setf (context-declarations-imports cdecls) nil))

