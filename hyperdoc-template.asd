;;;; System definitions
;;
;;;; This file is in the public domain

(defsystem :hyperdoc-template
  :description "A template for a packaged Hyperdoc"
  :author "Konrad Hinsen <konrad.hinsen@fastmail.net>"
  :license  "GPL"
  :version "0.0.1"
  :source-control (:git "https://codeberg.org/khinsen/hyperdoc-template.git")
  :serial t
  :depends-on (:html-inspector-views  ;; HTML views
               :hyperdoc              ;; HyperDoc core
               ;; more dependencies
               )
  :components ((:module "hyperdoc"
                :serial t
                :components ((:file "package")
                             ;; other code files go here
                             (:file "hyperdoc")))))

(defsystem :hyperdoc-template/explorer
  :description "Exploration environment for the hyperdoc-template"
  :author "Konrad Hinsen <konrad.hinsen@fastmail.net>"
  :license  "GPL"
  :version "0.0.1"
  :source-control (:git "https://codeberg.org/khinsen/hyperdoc-template.git")
  :serial t
  :depends-on (:hyperdoc-template
               :hyperdoc/explorer
               :clog-moldable-inspector)
  :components ((:file "explore")))
