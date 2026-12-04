;;;; Package definitions
;;
;;;; Copyright (c) 2025-2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(defpackage #:leibniz.infrastructure
  (:use #:cl)
  (:export #:equal?
           #:clone-instance
           ;; Exported symbols without any attached definitions
           #:args-of
           #:arity-of
           #:builtins-of
           #:condition-of
           #:context-of
           #:declarations-of
           #:dependees-of
           #:dependencies-of
           #:environment-of
           #:equations-of
           #:errors?-of
           #:hyperbook-of
           #:hyperbook-id-of
           #:identifier-of
           #:imports-of
           #:k-rank-of
           #:label-of
           #:left-pattern-of
           #:name-of
           #:op-name-of
           #:op-of
           #:ops-of
           #:origin-of
           #:page-id-of
           #:page-objects-of
           #:page-of
           #:page-ref-of
           #:pattern-of
           #:ranks-of
           #:replacement-of
           #:right-pattern-of
           #:rules-of
           #:sort-names-of
           #:sorts-of
           #:source-map-of
           #:source-of
           #:subsort-of
           #:subsorts-of
           #:supersort-of
           #:symbol-of
           #:term-of
           #:terms-of
           #:value-of
           #:var-of
           #:var-name-of
           #:var-names-of
           #:vars-of
           #:👀content
           #:👀context
           #:👀declarations
           #:👀examples
           #:👀equations
           #:👀op-graph
           #:👀operators
           #:👀page
           #:👀parts
           #:👀ranks
           #:👀rules
           #:👀sort-graph
           #:👀term
           #:👀tree))

(defpackage #:leibniz.names
  (:use #:cl
        #:leibniz.infrastructure)
  (:local-nicknames (#:views #:html-inspector-views))
  (:import-from #:arrow-macros
                #:-> #:-<> #:->> #:-<>> #:<> #:some-> #:some->>)
  (:export #:name
           #:op-name
           #:prefix-op-name #:infix-op-name #:noarg-op-name #:sort-name
           #:bracket-op-name #:subscript-op-name #:superscript-op-name
           #:tuple-op-name
           #:var-name
           #:op-name<))

(defpackage #:leibniz.unparser
  (:use #:cl
        #:leibniz.infrastructure
        #:leibniz.names)
  (:local-nicknames (#:views #:html-inspector-views))
  (:import-from #:arrow-macros
                #:-> #:-<> #:->> #:-<>> #:<> #:some-> #:some->>)
  (:import-from #:alexandria
                #:if-let #:when-let #:compose)
  (:export #:print-leibniz-syntax
           #:syntax-items
           #:*comma*
           #:*space*
           #:*left-parenthesis*
           #:*right-parenthesis*
           #:*left-bracket*
           #:*right-bracket*
           #:*subscript*
           #:*un-subscript*
           #:*superscript*
           #:*un-superscript*
           #:*vars-declared*))

(defpackage #:leibniz.declarations
  (:use #:cl
        #:leibniz.infrastructure
        #:leibniz.names
        #:leibniz.unparser)
  (:import-from #:arrow-macros
                #:-> #:-<> #:->> #:-<>> #:<> #:some-> #:some->>)
  (:import-from #:alexandria
                #:if-let #:when-let #:compose)
  (:local-nicknames (#:hb #:hyperbook)
                    (#:views #:html-inspector-views)
                    (#:views/standard #:html-inspector-views/standard))
  (:import-from #:trivia
                #:match #:defun-match)
  (:export ;; classes
           #:origin
           #:erroneous-declaration
           #:import-declaration
           #:builtin-declaration
           #:sort-declaration
           #:subsort-declaration
           #:op-declaration
           #:op-term#
           #:var-term#
           #:literal-term#
           #:function-term#
           #:rule-declaration
           #:equation-declaration
           #:context-declarations
           #:term#-with-origin
           ;; functions
           #:add-origin
           #:assign-leibniz-objects-from-declarations
           #:normalize #:normalization-error))

(defpackage #:leibniz.parser
  (:use #:cl
        #:leibniz.infrastructure
        #:leibniz.names
        #:leibniz.declarations
        #:esrap
        #:cl-unicode)
  (:local-nicknames (#:hb #:hyperbook)
                    (#:hd #:hyperdoc))
  (:import-from #:arrow-macros
                #:-> #:-<> #:->> #:-<>> #:<> #:some-> #:some->>)
  (:export #:parse-builtin-declaration
           #:parse-sort-declaration
           #:parse-subsort-declaration
           #:parse-sort-or-subsort-declaration
           #:parse-op-declaration
           :parse-term :parse-term-with-origin
           #:parse-rule-declaration
           #:parse-equation-declaration))

(defpackage #:leibniz.sorts
  (:use #:cl
        #:leibniz.infrastructure
        #:leibniz.names
        #:leibniz.declarations)
  (:shadow #:sort)
  (:local-nicknames (#:views #:html-inspector-views))
  (:import-from #:arrow-macros
                #:-> #:-<> #:->> #:-<>> #:<> #:some-> #:some->>)
  (:import-from #:alexandria
                #:if-let #:when-let #:compose)
  (:export #:sort
           #:kind
           #:sort-graph #:make-sort-graph
           #:copy-sort-graph
           #:sorts #:kinds #:direct-subsorts #:direct-supersorts
           #:subsort-relations
           #:subsorts #:supersorts #:is-subsort?
           #:topsorts
           #:cycle-in-subsort-relations
           #:subsort))

(defpackage #:leibniz.operators
  (:use #:cl
        #:leibniz.infrastructure
        #:leibniz.names
        #:leibniz.unparser
        #:leibniz.declarations
        #:leibniz.sorts)
  (:shadowing-import-from #:leibniz.sorts #:sort)
  (:local-nicknames (#:hd #:hyperdoc)
                    (#:views #:html-inspector-views))
  (:import-from #:arrow-macros
                #:-> #:-<> #:->> #:-<>> #:<> #:some-> #:some->>)
  (:import-from #:alexandria
                #:if-let #:when-let #:compose)
  (:export #:builtin
           #:signature
           #:extend-to-signature
           #:copy-signature
           #:ops
           #:op
           #:rank
           #:arity-contains-kind?
           #:operator-not-monotonic
           #:sorts-in-same-kind
           #:value-kind-mismatch
           #:find-rank
           #:lookup-rank #:lookup-sorts #:lookup-literal-sorts
           #:no-matching-operator #:no-matching-rank
           #:ranks-yielding-sort #:builtins-yielding-sort
           #:random-value))

(defpackage #:leibniz.terms
  (:use #:cl
        #:leibniz.infrastructure
        #:leibniz.names
        #:leibniz.unparser
        #:leibniz.declarations
        #:leibniz.sorts
        #:leibniz.operators)
  (:shadowing-import-from #:leibniz.sorts #:sort)
  (:local-nicknames (#:views #:html-inspector-views))
  (:import-from #:arrow-macros
                #:-> #:-<> #:->> #:-<>> #:<> #:some-> #:some->>)
  (:import-from #:alexandria
                #:if-let #:when-let #:compose)
  (:import-from #:serapeum
                #:dict)
  (:export #:term #:op-term #:var-term #:literal-term
           #:make-op-term #:make-literal-term #:is-literal?
           #:make-term
           #:term-declaration
           #:match-term
           #:substitute-vars
           #:html-representation*))

(defpackage #:leibniz.rules-equations
  (:use #:cl
        #:leibniz.infrastructure
        #:leibniz.names
        #:leibniz.unparser
        #:leibniz.declarations
        #:leibniz.sorts
        #:leibniz.operators
        #:leibniz.terms)
  (:shadowing-import-from #:leibniz.sorts #:sort)
  (:local-nicknames (#:views #:html-inspector-views))
  (:import-from #:arrow-macros
                #:-> #:-<> #:->> #:-<>> #:<> #:some-> #:some->>)
  (:import-from #:alexandria
                #:if-let #:when-let #:compose)
  (:export #:rule #:make-rule #:make-rules
           #:term-function
           #:equation #:make-equation #:make-equations
           #:rule-declaration #:equation-declaration
           #:no-booleans-in-signature
           #:condition-not-boolean
           #:parts-of-rule-view))

(defpackage #:leibniz.contexts
  (:use #:cl
        #:leibniz.infrastructure
        #:leibniz.names
        #:leibniz.declarations
        #:leibniz.sorts
        #:leibniz.operators
        #:leibniz.terms
        #:leibniz.rules-equations)
  (:shadowing-import-from #:leibniz.sorts
                          #:sort)
  (:local-nicknames (#:hb #:hyperbook)
                    (#:hd #:hyperdoc)
                    (#:views #:html-inspector-views))
  (:import-from #:arrow-macros
                #:-> #:-<> #:->> #:-<>> #:<> #:some-> #:some->>)
  (:import-from #:alexandria
                #:if-let #:when-let #:compose)
  (:export #:context
           #:extend-to-context #:make-context #:copy-context
           #:add-rules #:add-equations
           #:labeled-rule #:labeled-rules #:labeled-equations))

(defpackage #:leibniz.random
  (:use #:cl
        #:leibniz.infrastructure
        #:leibniz.names
        #:leibniz.sorts
        #:leibniz.operators
        #:leibniz.terms
        #:leibniz.rules-equations
        #:leibniz.contexts)
  (:shadowing-import-from #:leibniz.sorts #:sort)
  (:import-from #:arrow-macros
                #:-> #:-<> #:->> #:-<>> #:<> #:some-> #:some->>)
  (:import-from #:alexandria
                #:if-let #:when-let #:compose)
  (:export #:random-term))

(defpackage #:leibniz.rewriting
  (:use #:cl
        #:leibniz.infrastructure
        #:leibniz.names
        #:leibniz.unparser
        #:leibniz.declarations
        #:leibniz.sorts
        #:leibniz.operators
        #:leibniz.terms
        #:leibniz.rules-equations
        #:leibniz.contexts)
  (:shadowing-import-from #:leibniz.sorts #:sort)
  (:local-nicknames (#:views #:html-inspector-views))
  (:import-from #:arrow-macros
                #:-> #:-<> #:->> #:-<>> #:<> #:some-> #:some->>)
  (:import-from #:alexandria
                #:if-let #:when-let #:compose)
  (:export #:reduce-term
           #:rewrite-term
           #:match-rule
           #:match-rule-and-check-condition
           #:matching-rules
           #:apply-rule))

(defpackage #:leibniz.hyperdoc
  (:use #:cl
        #:leibniz.infrastructure
        #:leibniz.parser
        #:leibniz.declarations
        #:leibniz.contexts)
  (:local-nicknames (#:hb #:hyperbook)
                    (#:hd #:hyperdoc)
                    (#:views #:html-inspector-views)
                    (#:views/standard #:html-inspector-views/standard))
  (:import-from #:arrow-macros
                #:-> #:-<> #:->> #:-<>> #:<> #:some-> #:some->>)
  (:import-from #:alexandria
                #:if-let #:when-let #:compose)
  (:export #:leibniz-hyperdoc
           #:defhyperdoc/leibniz
           #:leibniz-html-page
           #:*hyperdoc*))

(defpackage #:leibniz.pages
  (:use #:cl
        #:leibniz.infrastructure
        #:leibniz.parser
        #:leibniz.declarations
        #:leibniz.sorts
        #:leibniz.operators
        #:leibniz.terms
        #:leibniz.rules-equations
        #:leibniz.contexts
        #:leibniz.hyperdoc)
  (:local-nicknames (#:hb #:hyperbook)
                    (#:hd #:hyperdoc)
                    (#:views #:html-inspector-views)
                    (#:views/standard #:html-inspector-views/standard))
  (:shadowing-import-from #:leibniz.sorts #:sort)
  (:import-from #:arrow-macros
                #:-> #:-<> #:->> #:-<>> #:<> #:some-> #:some->>)
  (:import-from #:alexandria
                #:if-let #:when-let #:compose)
  (:export #:extract-declarations
           #:*leibniz-html-page-assets*
           #:page-context #:make-page-context
           #:find-context #:context-exists? #:find-context-error
           #:forget-context
           #:*page-contexts* #:*page-context-errors*))

(defpackage #:leibniz.dsl
  (:use #:cl
        #:leibniz.infrastructure
        #:leibniz.parser
        #:leibniz.declarations
        #:leibniz.sorts
        #:leibniz.operators
        #:leibniz.terms
        #:leibniz.rules-equations
        #:leibniz.contexts
        #:leibniz.pages)
  (:shadowing-import-from #:leibniz.sorts #:sort)
  (:local-nicknames (#:hb #:hyperbook))
  (:import-from #:trivia
                #:match)
  (:export #:sort-graph
           #:sort
           #:signature #:ops #:builtins
           #:term
           #:literal
           #:rule #:rules
           #:equation #:equations
           #:with-signature #:with-context #:with-current-context
           #:context
           #:page-context))

(defpackage #:leibniz.utilities
  (:use #:cl
        #:leibniz.infrastructure
        #:leibniz.unparser)
  (:export #:leibniz-syntax))

(defpackage #:leibniz
  (:use #:cl
        #:leibniz.utilities)
  (:local-nicknames (#:hb #:hyperbook)
                    (#:hd #:hyperdoc)
                    (#:views #:html-inspector-views)
                    (#:views/standard #:html-inspector-views/standard))
  (:import-from #:leibniz.infrastructure
                #:equal?)
  (:import-from #:leibniz.contexts
                #:labeled-rule #:labeled-rules #:labeled-equations)
  (:import-from #:leibniz.hyperdoc
                #:*hyperdoc*
                #:defhyperdoc/leibniz)
  (:import-from #:leibniz.pages
                #:find-context)
  (:export #:*hyperdoc*
           #:defhyperdoc/leibniz
           #:equal?
           #:find-context
           #:labeled-rule #:labeled-rules #:labeled-equations
           #:leibniz-syntax))
