(defsystem "markdown-protocol"
  :version "0.2.0"
  :description "CommonMark-subset markdown parser (plus GFM tables and ~~strike~~) producing a plain-list block / inline AST"
  :author "egao1980"
  :license "MIT"
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "entities")
               (:file "util")
               (:file "inline")
               (:file "autolink")
               (:file "block")
               (:file "markdown")
               (:file "writer"))
  :in-order-to ((test-op (test-op "markdown-protocol/tests"))))

(defsystem "markdown-protocol/tests"
  :depends-on ("markdown-protocol" "rove" "json-protocol" "json-backend-jzon"
               "encoding-protocol")
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "spec-html")
               (:file "block-test")
               (:file "inline-test")
               (:file "document-test")
               (:file "feature-test")
               (:file "spec-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
