(defsystem "markdown-protocol"
  :version "0.6.0"
  :description "CommonMark 0.31.2 + GFM markdown parser and writer over a plain-list block / inline AST"
  :author "Nikolai Matiushev"
  :license "MIT"
  ;; case folding of link labels, punctuation around emphasis (#12)
  :depends-on ((:version "unicode-protocol" "0.2.1") (:version "cl-stack-unicode" "0.1.0"))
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
  :depends-on ("markdown-protocol" (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2")
               "json-protocol" "json-backend-jzon"
               "encoding-protocol")
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "spec-html")
               (:file "block-test")
               (:file "inline-test")
               (:file "document-test")
               (:file "feature-test")
               (:file "spec-test")
               (:file "hostile-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
