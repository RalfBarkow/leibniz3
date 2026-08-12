;;;; Inspector views for esrap objects
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(defpackage #:leibniz.esrap-views
  (:use #:cl)
  (:local-nicknames (#:views #:html-inspector-views)
                    (#:views/standard #:html-inspector-views/standard)))

(in-package #:leibniz.esrap-views)

(views:defview views/standard:👀error-message (error esrap:esrap-parse-error)
  (views:html-view :title "Error" :priority 1
    (views:html
      (:pre :class "inspector-error"
            (views:esc (princ-to-string error))))))

