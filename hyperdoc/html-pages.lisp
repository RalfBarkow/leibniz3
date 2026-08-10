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
  (let ((tag (-> element plump:tag-name))
        (text (-> element plump:text))
        (classes (-> element (plump:get-attribute "class"))))
    (views:html
      (if classes
          (views:fmt "<~a class=\"~a\">" tag classes)
          (views:fmt "<~a>" tag))
      (views:esc text)
      (views:fmt "</~a>" tag))))

(plump:define-tag-dispatcher (leibniz-sort-tag *leibniz-tags*) (name)
  (string-equal name "leibniz-sort"))

(plump:define-tag-printer leibniz-sort-tag (element)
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
