;;;; HyperDoc and page subclasses
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz)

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
       (change-class ,var-symbol 'leibniz-hyperdoc))))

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

;;
;; Process Leibniz code elements after a page has been loaded
;;

(defmethod hd:load-page :after ((page leibniz-html-page))
  (forget-context (-> page hb:hyperbook-of hb:id-of) (-> page hb:id-of))
  (let ((declarations (extract-declarations page)))
    (setf (declarations-of page) declarations)
    (when declarations
      (assign-leibniz-objects-from-declarations
       declarations (terms-of page)
       (page-objects-of page)))))

;;
;; Sort graph view on pages
;;

(views:defview 👀sort-graph (page leibniz-html-page)
  (when (declarations-of page)
    (-> (find-context (-> page hb:hyperbook-of hb:id-of)
                      (-> page hb:id-of))
      sort-graph-of
      views:thunk
      (views:delegate #'👀sort-graph :title "Sorts" :priority 4))))

;;
;; Operator view on pages
;;

(views:defview 👀operators (page leibniz-html-page)
  (when (declarations-of page)
    (-> (find-context (-> page hb:hyperbook-of hb:id-of)
                      (-> page hb:id-of))
      signature-of
      views:thunk
      (views:delegate #'👀operators :title "Operators" :priority 5))))

;;
;; Context view on pages
;;

(views:defview 👀context (page leibniz-html-page)
  (when (declarations-of page)
    (let ((context-slots-thunk
            (views:thunk
              (handler-case
                  (-> (find-context (-> page hb:hyperbook-of hb:id-of)
                                    (-> page hb:id-of))
                    views/standard::slot-values)
                (error (c) (list (cons "error" c)))))))
      (views:key-value-table-view context-slots-thunk
                                  :title "Context"
                                  :priority 7))))
