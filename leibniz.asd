;;;; System definitions
;;
;;;; Copyright (c) 2025-2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(defsystem :leibniz
  :description "A Digital Scientific Notation"
  :author "Konrad Hinsen <konrad.hinsen@fastmail.net>"
  :license  "GPL"
  :version "0.0.1"
  :source-control (:git "https://codeberg.org/khinsen/leibniz.git")
  :serial t
  :depends-on (:html-inspector-views  ;; HTML views
               :html-inspector-views/standard  ;; View standard library
               :hyperdoc              ;; HyperDoc core
               :hyperdoc/explorer     ;; HyperDoc GUI code
               :cl-unicode            ;; used by the parser
               :esrap
               :trivia
               :alexandria
               :serapeum
               :arrow-macros
               :float-features)
  :components ((:module "leibniz"
                :serial t
                :components ((:file "packages")
                             (:file "equality")
                             (:file "cloning")
                             (:file "names")
                             (:file "unparser")
                             (:file "declarations")
                             (:file "declaration-normalization")
                             (:file "parser")
                             ;; The code in esrap-views should be moved
                             ;; elsewhere; it is not specific to Leibniz.
                             (:file "esrap-views")
                             (:file "sorts")
                             (:file "operators")
                             (:file "builtins")
                             (:file "terms")
                             (:file "rules-equations")
                             (:file "contexts")
                             (:file "rewriting")
                             ;; (:file "contextual-data")
                             (:file "random-data")
                             (:file "hyperdoc-classes")
                             (:file "html-pages")
                             (:file "page-contexts")
                             (:file "dsl")
                             (:file "hyperdoc")
                             (:file "utilities"))))
  :in-order-to ((test-op (test-op :leibniz/test))))

(defsystem :leibniz/examples
  :description "Leibniz examples"
  :author "Konrad Hinsen <konrad.hinsen@fastmail.net>"
  :license  "GPL"
  :version "0.0.1"
  :source-control (:git "https://codeberg.org/khinsen/leibniz.git")
  :serial t
  :depends-on (:hyperdoc
               :leibniz
               :tabular-data
               :html-inspector-views-plotly)
  :components ((:module "examples"
                :serial t
                :components ((:file "packages")
                             (:file "recurrence-relations")
                             (:file "lv-recurrence-relations")
                             (:file "function-plots")
                             (:file "hyperdoc")))))

(defsystem :leibniz/test
  :description "Leibniz test suite"
  :author "Konrad Hinsen <konrad.hinsen@fastmail.net>"
  :license  "GPL"
  :version "0.0.1"
  :source-control (:git "https://codeberg.org/khinsen/leibniz.git")
  :serial t
  :depends-on (:leibniz
               :leibniz/examples
               :fiveam
               :alexandria
               :serapeum)
  :components ((:module "tests"
                :serial t
                :components ((:file "suite")
                             (:file "equality-tests")
                             (:file "name-tests")
                             (:file "parser-tests")
                             (:file "declaration-tests")
                             (:file "sort-tests")
                             (:file "operator-tests")
                             (:file "term-tests")
                             (:file "rule-equation-tests")
                             (:file "rewriting-tests")
                             (:file "number-tests"))))
  :perform (test-op (op c)
                    (symbol-call :fiveam :run!
                                 (find-symbol* :all-tests :leibniz.tests))))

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
