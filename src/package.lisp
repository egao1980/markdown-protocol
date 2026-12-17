(defpackage #:markdown-protocol
  (:use #:cl)
  (:nicknames #:stack-markdown)
  (:export #:parse-markdown #:parse-markdown-document #:+gfm-extensions+
           #:*markdown-max-nesting*
           #:write-markdown))
