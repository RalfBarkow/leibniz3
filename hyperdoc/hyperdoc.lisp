;;;; HyperDoc definition
;;
;;;; Copyright (c) 2025-2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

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
   (context :accessor context-of
            :type (or null context)
            :initform nil
            :documentation "The context built from the page.")
   (code-objects :accessor code-objects-of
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
  (setf (declarations-of page)
        (extract-declarations page))
  (assign-code-objects-from-declarations (declarations-of page)
                                         (code-objects-of page))
  (setf (context-of page)
        (make-instance 'context :declarations (declarations-of page))))

;;
;; The HyperDoc of Leibniz itself.
;;

(defhyperdoc/leibniz *hyperdoc*
  ;; The title and id of the hyperdoc.
  :title "Leibniz: a Digital Scientific Notation"
  :id "leibniz"
  ;; The system name as defined in hyperdoc-template.asd
  :asdf-system-name "leibniz"
  ;; The subdirectory containing the hyperdoc. Must be defined as
  ;; a module in the system definition (hyperdoc-template.asd).
  :subdirectory "hyperdoc"
  ;; The id of the main page of the Hyperdoc. This is the page
  ;; displayed when you open a Hyperdoc.
  :main-page-id "Leibniz"
  ;; The list of tool identifiers (optional).
  :tools '()
  ;; The list of data objects (a list of (var-symbol . "Title") pairs)
  ;; (optional)
  :data '())
