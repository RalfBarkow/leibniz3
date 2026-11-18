;;;; HyperDoc definition
;;
;;;; Copyright (c) 2025-2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.hyperdoc)

;;
;; Leibniz' HyperDoc
;;

(defhyperdoc/leibniz *hyperdoc*
  ;; The title and id of the hyperdoc.
  :title "Leibniz: a Digital Scientific Notation"
  :id "leibniz"
  ;; The system name as defined in hyperdoc-template.asd
  :asdf-system-name "leibniz"
  ;; The subdirectory containing the hyperdoc. Must be defined as
  ;; a module in the system definition (hyperdoc-template.asd).
  :subdirectory "leibniz"
  ;; The id of the main page of the Hyperdoc. This is the page
  ;; displayed when you open a Hyperdoc.
  :main-page-id "Leibniz in a nutshell"
  ;; The list of tool identifiers (optional).
  :tools '()
  ;; The list of data objects (a list of (var-symbol . "Title") pairs)
  ;; (optional)
  :data '())


;; (hd:defhyperdoc *hyperdoc* :id "leibniz" :title
;;                  "Leibniz: a Digital Scientific Notation" :asdf-system-name
;;                  "leibniz" :subdirectory "leibniz" :main-page-id "Leibniz"
;;                  :tools 'nil :data 'nil)
;; (eval-when (:load-toplevel)
;;   (change-class *hyperdoc* 'leibniz-hyperdoc)
;;   (hd:ensure-pages-loaded *hyperdoc*))

;; (eval-when (:load-toplevel)
;;   (build-all-contexts *hyperdoc*))
