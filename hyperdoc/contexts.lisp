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
  (or (gethash (cons hyperbook-id page-id) *contexts*)
      (setf (gethash (cons hyperbook-id page-id) *contexts*)
            (make-context hyperbook-id page-id))))

(defun make-context (hyperbook-id page-id)
  (let* ((page (hb:find-page hyperbook-id page-id))
         (context (make-instance 'context
                                 :hyperbook-id hyperbook-id
                                 :page-id page-id
                                 :declarations (-> page
                                                 leibniz:declarations-of
                                                 copy-context-declarations))))
    (normalize-declarations (declarations-of context))
    (update-dependency-graph context)
    context))

(defun normalize-declarations (cdecls)
  (setf (context-declarations-rules cdecls)
        (mapcar #'normalize (context-declarations-rules cdecls)))
  (setf (context-declarations-axioms cdecls)
        (mapcar #'normalize (context-declarations-axioms cdecls))))

(defun update-dependency-graph (context)
  (loop for import in (-> context declarations-of context-declarations-imports)
        for hb-id = (import-declaration-hyperbook import)
        for page-id = (import-declaration-page import)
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
