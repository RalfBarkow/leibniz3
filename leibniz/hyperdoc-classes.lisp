;;;; HyperDoc and page subclasses
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.hyperdoc)

;;
;; A subclass of HyperDoc that adds nothing but permits
;; specializing methods on Leibniz-augmented HyperDocs.
;;

(defclass leibniz-hyperdoc (hyperdoc:hyperdoc) ())

(defmacro defhyperdoc/leibniz (var-symbol
                               &key id title asdf-system-name subdirectory
                                 main-page-id tools data)
  `(progn
     (hyperdoc:defhyperdoc ,var-symbol
       :id ,id
       :title ,title
       :asdf-system-name ,asdf-system-name
       :subdirectory ,subdirectory
       :main-page-id ,main-page-id
       :tools ,tools
       :data ,data)
     (eval-when (:load-toplevel)
       (change-class ,var-symbol 'leibniz-hyperdoc)
       ;; Load all pages
       (hd:ensure-pages-loaded ,var-symbol)
       ;; Build all contexts
       (build-all-contexts ,var-symbol))))

(defun build-context (page)
  (when (declarations-of page)
    (leibniz.pages:find-context (-> page hb:hyperbook-of hb:id-of)
                                (-> page hb:id-of))))

(defun build-all-contexts (hd)
  (loop for page in (hd:text-pages hd)
        do (build-context page)))

(defmethod views:title-bar-action-buttons ((hdoc leibniz-hyperdoc))
  (when (hd:writable-of hdoc)
    (views:action-button "Reload"
                         (views:thunk
                           (loop for page in (hd:text-pages hdoc)
                                 do (apply #'leibniz.pages:forget-context
                                           (hb:ids-of page)))
                           (hd::reload-text-pages hdoc)
                           (build-all-contexts hdoc)
                           t))))

;;
;; A page subclass adds slots for the code-related data structures.
;;

(defclass leibniz-html-page (hd:html-page)
  ((declarations :accessor declarations-of
                 :type (or null context-declarations)
                 :initform nil
                 :documentation "The declarations extracted from the page.")
   (terms :accessor terms-of :type list :initform nil
          :documentation "The terms found in the page.")
   (page-objects :accessor page-objects-of
                 :type hash-table
                 :initform (make-hash-table :test #'equal)
                 :documentation "The mapping from source declarations to object
derived from them. They can be declarations, context items, or errors.")))

(defmethod hd:page-class ((hd leibniz-hyperdoc) (filetype (eql :html)))
  (declare (ignore hd))
  (find-class 'leibniz-html-page))

(defmethod declarations-of ((page hb:page))
  nil)

;;
;; Process Leibniz code elements after a page has been loaded
;;

(defmethod hd:load-page :after ((page leibniz-html-page))
  (leibniz.pages:forget-context (-> page hb:hyperbook-of hb:id-of)
                                (-> page hb:id-of))
  (let ((declarations (leibniz.pages:extract-declarations page)))
    (setf (declarations-of page) declarations)
    (when declarations
      (assign-leibniz-objects-from-declarations
       declarations (terms-of page)
       (page-objects-of page)))))

;;
;; Make the reload button build the context after reloading the page
;;

(defmethod views:title-bar-action-buttons ((page leibniz-html-page))
  (when (hd:writable-of (hb:hyperbook-of page))
    (views:action-button "Reload"
                         (views:thunk
                           (hd:load-page page)
                           (build-context page)
                           t))))

;;
;; Show the hyperbook title in the inspector pane
;;

(defmethod views:title-bar-representation ((page leibniz-html-page))
  (views:html
    (views:esc (hb:title-of page))
    (:small
     (views:esc " (")
     (views:esc (hb:title-of (hb:hyperbook-of page)))
     (views:esc ")"))))

;;
;; Declaration view on pages
;;

(views:defview 👀declarations (page leibniz-html-page)
  (when-let (cdecls (declarations-of page))
    (-> cdecls
        views/standard:👀slots
        (views:rename :title "Declarations" :priority 3))))

;;
;; Sort graph view on pages
;;

(views:defview 👀sort-graph (page leibniz-html-page)
  (when-let (context (context-or-nil page))
    (views:delegate context #'👀sort-graph :title "Sorts" :priority 4)))

(defun context-or-nil (page)
  (when-let (decls (declarations-of page))
    (unless (errors?-of decls)
      (when (apply #'leibniz.pages:context-exists? (hb:ids-of page))
        (apply #'leibniz.pages:find-context (hb:ids-of page))))))

;;
;; Operator view on pages
;;

(views:defview 👀operators (page leibniz-html-page)
  (when-let (context (context-or-nil page))
    (views:delegate context '👀operators :title "Operators" :priority 5)))

;;
;; Context view on pages
;;

(views:defview 👀context (page leibniz-html-page)
  (when-let (context (context-or-nil page))
    (-> context
      views/standard::slot-values
      (views:key-value-table-view :title "Context" :priority 7))))

(views:defview 👀context-error (page leibniz-html-page)
  (when-let (condition (apply #'leibniz.pages:find-context-error (hb:ids-of page)))
    (-> condition
      views/standard:👀error-message
      (views:rename :title "Error" :priority 7))))
