;;;; System definitions
;;
;;;; Copyright (c) 2025 Konrad Hinsen <konrad.hinsen@fastmail.net>

(defsystem :leibniz
  :description "A Digital Scientific Notation"
  :author "Konrad Hinsen <konrad.hinsen@fastmail.net>"
  :license  "GPL"
  :version "0.0.1"
  :source-control (:git "https://codeberg.org/khinsen/leibniz.git")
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

(defsystem :leibniz/explorer
  :description "Exploration environment for the Leibniz"
  :author "Konrad Hinsen <konrad.hinsen@fastmail.net>"
  :license  "GPL"
  :version "0.0.1"
  :source-control (:git "https://codeberg.org/khinsen/leibniz.git")
  :serial t
  :depends-on (:leibniz
               :hyperdoc/explorer
               :clog-moldable-inspector)
  :components ((:file "explore")))
