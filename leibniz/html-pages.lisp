;;;; Rendering HTML pages containing Leibniz code
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package :leibniz)

;;
;; Customize the content view on HTML pages
;;

(defvar *leibniz-tags* nil)

(defvar *leibniz-html-page-assets*
  (make-instance 'hyperbook:html-page-assets
                 :inherit hyperdoc:*hyperdoc-html-page-assets*
                 :paths (list (cons "/leibniz/"
                                    (asdf:system-relative-pathname
                                     :leibniz
                                     "assets/leibniz/")))
                 :css '("/leibniz/css/leibniz.css")
                 :tag-dispatchers '*leibniz-tags*))

(defmethod hyperbook:html-page-assets-of ((hd leibniz-hyperdoc))
  *leibniz-html-page-assets*)

(defun render-element (element)
  (let* ((source (-> element plump:text str:trim))
         (page hb:*current-page*)
         (page-object (gethash source (page-objects-of page) source))
         (error? (or (typep page-object 'leibniz.declarations:erroneous-declaration)
                     (typep page-object 'error)))
         (tag (-> element plump:tag-name))
         (classes (-> element (plump:get-attribute "class")))
         (classes (if error?
                      (str:concat classes " leibniz-error")
                      classes)))
    (views:html
      (views:fmt "<~a title=\"~a\"" tag source)
      (when classes
        (views:fmt " class=\"~a\"" classes))
      (views:fmt ">")
      (if error?
          (views:object-ref page-object :display source)
          (views:object-ref page-object))
      (views:fmt "</~a>" tag))))

(plump:define-tag-dispatcher (leibniz-sort-tag *leibniz-tags*) (name)
  (string-equal name "leibniz-sort"))

(plump:define-tag-printer leibniz-sort-tag (element)
  (render-element element)
  t)

(plump:define-tag-dispatcher (leibniz-subsort-tag *leibniz-tags*) (name)
  (string-equal name "leibniz-subsort"))

(plump:define-tag-printer leibniz-subsort-tag (element)
  (render-element element)
  t)

(plump:define-tag-dispatcher (leibniz-operator-tag *leibniz-tags*) (name)
  (string-equal name "leibniz-operator"))

(plump:define-tag-printer leibniz-operator-tag (element)
  (render-element element)
  t)

(plump:define-tag-dispatcher (leibniz-rule-tag *leibniz-tags*) (name)
  (string-equal name "leibniz-rule"))

(plump:define-tag-printer leibniz-rule-tag (element)
  (render-element element)
  t)

(plump:define-tag-dispatcher (leibniz-equation-tag *leibniz-tags*) (name)
  (string-equal name "leibniz-equation"))

(plump:define-tag-printer leibniz-equation-tag (element)
  (render-element element)
  t)

(plump:define-tag-dispatcher (leibniz-import-tag *leibniz-tags*) (name)
  (string-equal name "leibniz-import"))

(plump:define-tag-printer leibniz-import-tag (element)
  (let* ((page-id (plump:get-attribute element "page"))
         (hb-id (or (plump:get-attribute element "hyperbook")
                    (-> hb:*current-hyperbook* hb:id-of)))
         (page (hb:find-page hb-id page-id))
         (label (format nil "Page ~S in hyperbook ~S" page-id hb-id)))
    (views:html
      (:leibniz-import :title label
                       (cond
                         ((not page)
                          (views:html
                            (:span :class "leibniz-error"
                                   (views:esc label)
                                   (views:esc " not found"))))
                         ((context-exists? hb-id page-id)
                          (views:object-ref page))
                         (t
                          (views:html
                            (:span :class "leibniz-error"
                                   (views:object-ref page))))))))
  t)

(plump:define-tag-dispatcher (leibniz-builtin-tag *leibniz-tags*) (name)
  (string-equal name "leibniz-builtin"))

(plump:define-tag-printer leibniz-builtin-tag (element)
  (views:html
    (:leibniz-builtin (views:esc (-> element plump:text str:trim))))
  t)

(plump:define-tag-dispatcher (leibniz-term-tag *leibniz-tags*) (name)
  (string-equal name "leibniz-term"))

(plump:define-tag-printer leibniz-term-tag (element)
  (render-element element)
  t)
