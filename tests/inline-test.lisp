(in-package #:markdown-protocol/tests)

(defun pi* (string)
  "The inlines of STRING as one paragraph."
  (let ((blocks (md:parse-markdown string)))
    (assert (and (= 1 (length blocks)) (eq :paragraph (first (first blocks)))))
    (second (first blocks))))

(deftest inline-emphasis
  (ok (equal '((:emph ("a"))) (pi* "*a*")))
  (ok (equal '((:emph ("a"))) (pi* "_a_")))
  (ok (equal '((:strong ("a"))) (pi* "**a**")))
  (ok (equal '((:strong ("a"))) (pi* "__a__")))
  (ok (equal '((:emph ((:strong ("a"))))) (pi* "***a***")))
  (ok (equal '("a" (:emph ("b")) "c") (pi* "a*b*c")) "intraword *")
  (ok (equal '("snake_case_word") (pi* "snake_case_word")) "intraword _ is text")
  (ok (equal '((:strong ("a " (:emph ("b")) " c"))) (pi* "**a *b* c**")))
  (ok (equal '((:emph ("a " (:strong ("b")) " c"))) (pi* "*a **b** c*")))
  (ok (equal '("*a") (pi* "*a")) "unmatched")
  (ok (equal '("a * b *") (pi* "a * b *")) "not flanking")
  (ok (equal '("*" (:emph ("a"))) (pi* "**a*")) "the extra delimiter stays text")
  (ok (equal '((:emph ("a")) "*") (pi* "*a**")))
  (ok (equal '((:strike ("gone"))) (pi* "~~gone~~")))
  (ok (equal '((:strike ("one"))) (pi* "~one~")) "single tildes strike too (GFM)")
  (ok (equal '("x ~~~a~~~") (pi* "x ~~~a~~~")) "three tildes do not")
  (ok (equal '((:paragraph ("~~a~~"))) (md:parse-markdown "~~a~~" :extensions '()))
      "strikethrough off")
  (ok (equal '("a " (:emph ((:strong ("b")))) " c") (pi* "a ***b*** c")) "*** → emph around strong")
  (ok (equal '((:emph ("foo" (:strong ("bar")) "baz"))) (pi* "*foo**bar**baz*"))
      "multiple-of-3 rule"))

(deftest inline-code-spans
  (ok (equal '((:code "x")) (pi* "`x`")))
  (ok (equal '("a " (:code "b") " c") (pi* "a `b` c")))
  (ok (equal '((:code "a`b")) (pi* "``a`b``")) "a longer fence holds backticks")
  (ok (equal '((:code "`x`")) (pi* "`` `x` ``")) "one space stripped each side")
  (ok (equal '((:code "  ")) (pi* "`  `")) "all spaces: kept")
  (ok (equal '((:code "a b")) (pi* (format nil "`a~%b`"))) "newlines become spaces")
  (ok (equal '("`x") (pi* "`x")) "unmatched backtick is text")
  (ok (equal '((:code "*a*")) (pi* "`*a*`")) "no emphasis inside code"))

(deftest inline-escapes
  (ok (equal '("*a*") (pi* "\\*a\\*")))
  (ok (equal '("\\q") (pi* "\\q")) "a backslash before a non-punctuation char stays")
  (ok (equal '("[x](y)") (pi* "\\[x](y)")))
  (ok (equal '("a_b") (pi* "a\\_b"))))

(deftest inline-links
  (ok (equal '((:link "https://a.b" ("text"))) (pi* "[text](https://a.b)")))
  (ok (equal '((:link "u" ((:emph ("em")) " x"))) (pi* "[*em* x](u)")))
  (ok (equal '((:link "u" ("t"))) (pi* "[t](u \"title\")")) "title dropped")
  (ok (equal '((:link "a b" ("t"))) (pi* "[t](<a b>)")) "angle destination")
  (ok (equal '((:link "f(x)" ("t"))) (pi* "[t](f(x))")) "balanced parens")
  (ok (equal '((:link "" ("t"))) (pi* "[t]()")))
  (ok (equal '((:link "u" ("a [b] c"))) (pi* "[a [b] c](u)")) "nested brackets")
  (ok (equal '("[a]") (pi* "[a]")) "no destination: text (no reference links)")
  (ok (equal '("[a] (u)") (pi* "[a] (u)")) "a space before ( is not a link")
  (ok (equal '("[" (:link "u" ("b"))) (pi* "[[b](u)")))
  (ok (equal '("[a " (:link "v" ("b")) "](u)") (pi* "[a [b](v)](u)")) "no links inside links")
  (ok (equal '((:link "https://x.y/z" ("https://x.y/z"))) (pi* "<https://x.y/z>")) "autolink")
  (ok (equal '("<a b>") (pi* "<a b>")) "not an autolink")
  (ok (equal '("*" (:link "u" ("a*"))) (pi* "*[a*](u)")) "a link is a boundary for emphasis"))

(deftest inline-images
  (ok (equal '((:image "i.png" ("alt"))) (pi* "![alt](i.png)")))
  (ok (equal '((:image "i.png" ((:emph ("a")) " b"))) (pi* "![*a* b](i.png \"t\")"))
      "alt inlines; title dropped")
  (ok (equal '((:image "a b.png" ())) (pi* "![](<a b.png>)")) "empty alt, angle destination")
  (ok (equal '("x " (:image "i.png" ("y")) " z") (pi* "x ![y](i.png) z")))
  (ok (equal '((:link "u" ((:image "i.png" ("b"))))) (pi* "[![b](i.png)](u)"))
      "an image inside a link (badge)")
  (ok (equal '((:image "i.png" ("a " (:link "v" ("b"))))) (pi* "![a [b](v)](i.png)"))
      "a link inside alt text")
  (ok (equal '("!" (:link "u" ("a"))) (pi* "\\![a](u)")) "escaped !: a link")
  (ok (equal '("![a]") (pi* "![a]")) "no destination: text")
  (ok (equal '("![a](") (pi* "![a](")) "unclosed tail: text")
  (ok (equal '("![" (:link "u" ("b"))) (pi* "![[b](u)")) "an unmatched image bracket is text")
  (ok (equal '("wow!" (:soft-break) "x") (pi* (format nil "wow!~%x"))) "! alone is text"))

(deftest inline-breaks
  (ok (equal '("a" (:soft-break) "b") (pi* (format nil "a~%b"))))
  (ok (equal '("a" (:hard-break) "b") (pi* (format nil "a   ~%b"))))
  (ok (equal '("a" (:soft-break) "b") (pi* (format nil "a ~%b"))) "one space is soft")
  (ok (equal '((:emph ("a" (:soft-break) "b"))) (pi* (format nil "*a~%b*"))) "emphasis spans lines"))

(deftest-parametrize labels-match-by-unicode-case-folding
    ((label definition)
     ;; code points: the same on a Lisp that reads this file in another encoding
     ('(#x391 #x3A9) '(#x3B1 #x3C9))      ; Greek
     ('(#x1E9E) '(#x53 #x53))             ; capital sharp s, SS
     ('(#x3A3) '(#x3C2))                  ; sigma, final sigma
     ('(#x416) '(#x436))                  ; Cyrillic
     ('(#x10400) '(#x10428)))             ; Deseret, beyond the BMP
  (flet ((text (codes)
           (format nil "~{~A~}" (loop for code in codes
                                      collect (if (< code char-code-limit)
                                                  (code-char code)
                                                  (unicode-protocol:code-point-string code))))))
    (ok (equal (list (list :paragraph (list (list :link "/u" (list (text label))))))
               (md:parse-markdown (format nil "[~A]~%~%[~A]: /u~%" (text label) (text definition)))))))

(deftest only-ascii-digits-are-digits
  (let ((one (string (code-char #x661))))   ; Arabic-Indic digit one
    (flet ((text (s) (concatenate 'string one s)))
      (ok (equal (list (list :paragraph (list (text ". a")))) (md:parse-markdown (text ". a")))
          "no list marker")
      (ok (equal (list (format nil "&#~A;" one)) (pi* (format nil "&#~A;" one)))
          "no character reference")
      (ok (equal (text ". a") (string-right-trim '(#\Newline)
                                                 (md:write-markdown
                                                  (list (list :paragraph (list (text ". a")))))))
          "the writer escapes nothing"))))

(deftest a-lone-surrogate-parses
  (let ((lone (string (code-char #xD800))))
    (ok (equal (list (list :paragraph (list (list :link "/u" (list (concatenate 'string "A" lone "B"))))))
               (md:parse-markdown (format nil "[A~AB]~%~%[a~Ab]: /u~%" lone lone)))
        "in a link label, whose other letters are still folded")
    (ok (equal (list (list :emph (list (concatenate 'string lone "a" lone)))) (pi* (format nil "*~Aa~A*" lone lone)))
        "next to an emphasis delimiter")))
