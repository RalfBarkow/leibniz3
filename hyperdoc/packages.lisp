;;;; Package definitions
;;
;;;; Copyright (c) 2025 Konrad Hinsen <konrad.hinsen@fastmail.net>

(defpackage #:leibniz
  (:use #:cl)
  (:local-nicknames (#:views #:html-inspector-views))
  (:import-from :arrow-macros
   :-> :-<> :->> :-<>> :<> :some-> :some->>)
  (:shadow #:declaration)
  (:import-from :alexandria
   #:if-let #:when-let #:compose)
  (:import-from :arrow-macros
   #:-> #:-<> #:->> #:-<>> #:<> #:some-> #:some->>)
  (:export #:name
           #:make-tst #:make-var-spec #:make-literal
           #:make-sort-declaration #:make-subsort-declaration
           #:make-op-declaration
           #:make-rule-declaration
           #:make-axiom-declaration
           #:leibniz-hyperdoc #:defhyperdoc/leibniz
           #:*hyperdoc*))

(defpackage #:leibniz.parser
  (:use #:cl #:esrap #:cl-unicode)
  (:local-nicknames (#:views #:html-inspector-views)
                    (#:views/standard #:html-inspector-views/standard))
  (:import-from :arrow-macros
   :-> :-<> :->> :-<>> :<> :some-> :some->>)
  (:export #:op-identifier
           #:var-identifier
           #:integer-number
           #:rational-number
           #:fp-number
           #:string-literal
           #:term
           #:sort-declaration #:subsort-declaration
           #:op-declaration
           #:rule-declaration
           #:axiom-declaration)
  )
