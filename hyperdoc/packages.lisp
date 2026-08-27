;;;; Package definitions
;;
;;;; Copyright (c) 2025-2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(defpackage #:leibniz.infrastructure
  (:use #:cl)
  (:export #:equal?))

(defpackage #:leibniz.names
  (:use #:cl
        #:leibniz.infrastructure)
  (:import-from #:arrow-macros
                #:-> #:-<> #:->> #:-<>> #:<> #:some-> #:some->>)
  (:export #:name
           #:op-name
           #:prefix-op-name #:infix-op-name #:noarg-op-name
           #:bracket-op-name #:subscript-op-name #:superscript-op-name
           #:tuple-op-name
           #:var-name
           #:identifier-of))

(defpackage #:leibniz.unparser
  (:use #:cl
        #:leibniz.infrastructure
        #:leibniz.names)
  (:import-from #:arrow-macros
                #:-> #:-<> #:->> #:-<>> #:<> #:some-> #:some->>)
  (:export #:print-leibniz-syntax
           #:insert-commas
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
           #:*un-superscript*))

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
  (:export #:make-op-term #:op-term-op #:op-term-args
           #:make-var-term #:var-term-name #:var-term-sort
           #:make-literal-term #:literal-term-value
           #:make-origin
           #:leibniz-declaration-source #:leibniz-declaration-origin
           #:decl=
           #:make-erroneous-declaration #:erroneous-declaration
           #:make-import-declaration #:import-declaration-hyperbook
                                     #:import-declaration-page
           #:make-builtin-declaration #:builtin-declaration-name
           #:make-sort-declaration #:sort-declaration-name
           #:make-subsort-declaration #:subsort-declaration-subsort-name
                                      #:subsort-declaration-supersort-name
           #:make-op-declaration #:op-declaration-name
                                 #:op-declaration-arg-sort-names
                                 #:op-declaration-sort-names
           #:make-rule-declaration #:rule-declaration-label
                                   #:rule-declaration-pattern
                                   #:rule-declaration-condition
                                   #:rule-declaration-replacement
           #:make-axiom-declaration #:axiom-declaration-left-pattern
                                    #:axiom-declaration-right-pattern
                                    #:axiom-declaration-condition
           #:context-declarations #:copy-context-declarations
           #:make-context-declarations #:context-declarations-origin
                                       #:context-declarations-imports
                                       #:context-declarations-builtins
                                       #:context-declarations-sorts
                                       #:context-declarations-subsorts
                                       #:context-declarations-ops
                                       #:context-declarations-rules
                                       #:context-declarations-axioms
          #:assign-code-objects-from-declarations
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
  (:export #:op-identifier
           #:var-identifier
           #:integer-number
           #:rational-number
           #:fp-number
           #:string-literal
           #:term
           #:sort-declaration #:parse-sort-declaration
           #:subsort-declaration #:parse-subsort-declaration
           #:op-declaration #:parse-op-declaration
           #:rule-declaration #:parse-rule-declaration
           #:axiom-declaration #:parse-axiom-declaration
           #:extract-declarations))

(defpackage #:leibniz.contexts
  (:use #:cl
        #:leibniz.infrastructure
        #:leibniz.names
        #:leibniz.declarations)
  (:local-nicknames (#:hb #:hyperbook)
                    (#:hd #:hyperdoc)
                    (#:views #:html-inspector-views))
  (:import-from #:arrow-macros
                #:-> #:-<> #:->> #:-<>> #:<> #:some-> #:some->>)
  (:import-from #:alexandria
                #:if-let #:when-let #:compose)
  (:export #:context
           #:declarations-of
           #:find-context
           #:forget-context
           #:*contexts*))

(defpackage #:leibniz
  (:use #:cl
        #:leibniz.infrastructure)
  (:local-nicknames (#:hb #:hyperbook)
                    (#:hd #:hyperdoc)
                    (#:views #:html-inspector-views)
                    (#:views/standard #:html-inspector-views/standard))
  (:import-from #:leibniz.parser
                #:extract-declarations)
  (:import-from #:leibniz.declarations
                #:assign-code-objects-from-declarations)
  (:import-from #:leibniz.contexts
                #:context
                #:find-context
                #:forget-context)
  (:import-from #:arrow-macros
                #:-> #:-<> #:->> #:-<>> #:<> #:some-> #:some->>)
  (:import-from #:alexandria
                #:if-let #:when-let #:compose)
  (:export #:leibniz-hyperdoc #:defhyperdoc/leibniz
           #:leibniz-html-page #:declarations-of #:context-of #:code-objects-of
           #:*hyperdoc*))


