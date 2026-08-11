;;;; Inspector views for esrap objects
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.parser)

(views:defview views/standard:👀error-message (error esrap:esrap-parse-error)
  (views:html-view :title "Error" :priority 1
    (views:html
      (:pre :class "inspector-error"
            (views:esc (princ-to-string error))))))

