;;;; HTML pages containing Leibniz code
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
         (code-object (gethash source
                               (code-objects-of hb:*current-page*)
                               source))
         (tag (-> element plump:tag-name))
         (classes (-> element (plump:get-attribute "class")))
         (classes (if (typep code-object 'leibniz.declarations:erroneous-declaration)
                      (str:concat classes " parse-error")
                      classes)))
    (views:html
      (views:fmt "<~a title=\"~a\"" tag source)
      (when classes
        (views:fmt " class=\"~a\"" classes))
      (views:fmt ">")
      (views:object-ref code-object)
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

(plump:define-tag-dispatcher (leibniz-axiom-tag *leibniz-tags*) (name)
  (string-equal name "leibniz-axiom"))

(plump:define-tag-printer leibniz-axiom-tag (element)
  (render-element element)
  t)

