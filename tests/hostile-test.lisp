(in-package #:markdown-protocol/tests)

;;; Hostile input (2026-12-17 review, egao1980/cl-stack#892): parse time is
;;; linear (#6), nesting is capped so nothing exhausts the stack (#7), and
;;; the writer round-trips its three lost cases in linear time (#8).

(defun %rep (s n)
  (with-output-to-string (o) (dotimes (i n) (write-string s o))))

(defun %seconds (thunk)
  "Best of 3 runs, so a garbage collection or a busy CI machine during one
run does not count as a quadratic step."
  (loop repeat 3
        minimize (let ((t0 (get-internal-real-time)))
                   (funcall thunk)
                   (/ (- (get-internal-real-time) t0) internal-time-units-per-second))))

(defun %linear-p (make n options)
  "MAKE (n → markdown) parsed at N and 8N: the time grows at most 2.5 times as
much as the text does (for a text 8 times as long 20x, quadratic would be 64x),
plus 50 ms for timer noise. → (values ok t1 t8)."
  (let* ((small (funcall make n))
         (large (funcall make (* 8 n)))
         (t1 (%seconds (lambda () (apply #'md:parse-markdown small options))))
         (t8 (%seconds (lambda () (apply #'md:parse-markdown large options)))))
    (values (< t8 (+ 1/20 (* 5/2 (/ (length large) (length small)) t1))) t1 t8)))

(defun %backtick-runs (n)
  "Backtick runs of length 1..N, separated by a: about N²/2 characters, so 8N is
64 times the text of N."
  (with-output-to-string (o)
    (loop for k from 1 to n
          do (write-string (make-string k :initial-element #\`) o)
             (write-string "a" o))))

(deftest-parametrize parse-time-is-linear
    ((name make n options)
     :ids ("gfm autolink, trailing )" "html <!--" "html <![CDATA[" "html <?" "html <!X"
           "html open quote" "backtick runs" "reference definitions, own paragraphs"
           "reference definitions, one paragraph" "nested brackets" "nested emphasis"
           "gfm www. after _" "unclosed link destinations" "nested brackets with text"
           "footnote definitions")
     ("autolink" (lambda (n) (concatenate 'string "http://a.b/" (make-string n :initial-element #\)))) 1000
      (list :extensions md:+gfm-extensions+))
     ("comment" (lambda (n) (%rep "a <!-- " n)) 500 '(:html t))
     ("cdata" (lambda (n) (%rep "a <![CDATA[" n)) 500 '(:html t))
     ("pi" (lambda (n) (%rep "a <?" n)) 500 '(:html t))
     ("decl" (lambda (n) (%rep "a <!X" n)) 500 '(:html t))
     ("quote" (lambda (n) (%rep "a <a x=\"" n)) 500 '(:html t))
     ("backticks" #'%backtick-runs 100 '())
     ("refdef paragraphs" (lambda (n) (%rep (nl "x" "" "[a]: b" "") n)) 1000 '())
     ("refdefs" (lambda (n) (%rep (nl "[a]: b") n)) 4000 '())
     ("brackets" (lambda (n) (concatenate 'string (%rep "[" n) "a" (%rep "]" n))) 1000 '())
     ("emphasis" (lambda (n) (concatenate 'string (%rep "*a " n) (%rep "a* " n))) 1000 '())
     ("_www" (lambda (n) (%rep "_www.a" n)) 1000 (list :extensions md:+gfm-extensions+))
     ("link-open" (lambda (n) (%rep "[a](" n)) 1000 '())
     ("[a" (lambda (n) (concatenate 'string (%rep "[a" n) (%rep "]" n))) 2000 '())
     ("footnotes" (lambda (n) (with-output-to-string (o)
                                (dotimes (i n) (format o "[^~D]: x~%~%[^~D]~%~%" i i))))
      1000 (list :extensions md:+gfm-extensions+)))
  (multiple-value-bind (ok t1 t8) (%linear-p make n options)
    (ok ok (format nil "~A: ~,3F s at n=~D, ~,3F s at 8n" name t1 n t8))))

(deftest deep-emphasis-parses
  "#7: 100,000 nested *a … a* parse and return a list; past the cap the
emphasis is left as text."
  (let* ((n 100000)
         (blocks (md:parse-markdown (concatenate 'string (%rep "*a " n) (%rep "a* " n)))))
    (ok (and (consp blocks) (eq :paragraph (first (first blocks)))))
    (ok (<= (%inline-depth (second (first blocks))) md:*markdown-max-nesting*)
        "inline depth within *markdown-max-nesting*")
    (ok (stringp (md:write-markdown blocks)) "the writer copes too")))

(defun %inline-depth (inlines)
  "Deepest emphasis / link nesting in INLINES, without recursion."
  (let ((best 0) (stack (list (cons inlines 0))))
    (loop while stack
          do (destructuring-bind (items . d) (pop stack)
               (setf best (max best d))
               (dolist (x items)
                 (when (consp x)
                   (case (first x)
                     ((:emph :strong :strike) (push (cons (second x) (1+ d)) stack))
                     ((:link :image) (push (cons (third x) (1+ d)) stack)))))))
    best))

(deftest max-nesting-option
  (let ((md (concatenate 'string (%rep "*a " 10) (%rep "a* " 10))))
    (ok (= 10 (%inline-depth (second (first (md:parse-markdown md))))) "default cap is above 10")
    (ok (= 3 (%inline-depth (second (first (md:parse-markdown md :max-nesting 3))))) ":max-nesting 3")
    (ok (equal (md:parse-markdown md :max-nesting 3)
               (let ((md:*markdown-max-nesting* 3)) (md:parse-markdown md)))
        "the keyword defaults to *markdown-max-nesting*")
    (ok (equal '((:paragraph ((:emph ("a " (:emph ("b *c* d")) " e")))))
               (md:parse-markdown "*a *b *c* d* e*" :max-nesting 2))
        "emphasis past the cap is text with its delimiters")
    (ok (equal '((:paragraph ((:link "u" ("a ![b](v)")))))
               (md:parse-markdown "[a ![b](v)](u)" :max-nesting 1))
        "a link past the cap is its source text")
    (ok (equal '((:block-quote ((:block-quote ((:paragraph ("> a")))))))
               (md:parse-markdown "> > > a" :max-nesting 2))
        "blocks use the same cap")))

(deftest label-and-destination-bounds
  (ok (equal '((:paragraph ((:link "/u" ("x")))))
             (md:parse-markdown (format nil "[x]~%~%[x]: /u~%")))
      "a short shortcut reference still resolves")
  (let* ((long (make-string 1000 :initial-element #\x))
         (blocks (md:parse-markdown (format nil "[~A]~%~%[~A]: /u~%" long long))))
    (ok (every #'stringp (second (first blocks)))
        "a 1000-character label is no label (spec: at most 999)"))
  (ok (equal '((:paragraph ((:link "((((a))))" ("x")))))
             (md:parse-markdown "[x](((((a)))))"))
      "nested parens in a destination")
  (let ((blocks (md:parse-markdown (format nil "[x](~A~A)" (%rep "(" 33) (%rep ")" 33)))))
    (ok (every #'stringp (second (first blocks)))
        "33 nested parens: not a link (cmark's limit of 32)")))

(deftest writer-round-trips-review-cases
  "#8 (a) newline in a heading, (b) hard break in a heading, (c) a paragraph
that starts with inline HTML."
  (flet ((round-trip (md &rest options)
           (let ((ast (apply #'md:parse-markdown md options)))
             (equal ast (apply #'md:parse-markdown (md:write-markdown ast) options)))))
    (ok (round-trip "# a&#10;b") "(a) &#10; in an ATX heading")
    (ok (round-trip "# a # b \\#") "(a) # in heading text")
    (ok (round-trip "# `a#` b") "(a) # in a heading code span")
    (ok (round-trip (format nil "\\~%_  ~%===~%")) "(b) hard break in a setext heading")
    (ok (round-trip (format nil "a  ~%b~%---~%")) "(b) hard break mid heading")
    (ok (round-trip (format nil "~%[a]: b~%~C</b>" #\Tab) :html t) "(c) paragraph starting with </b>")
    (ok (round-trip (format nil "- [a]: b~%  <b>~%") :html t) "(c) the same in a list item")
    (ok (round-trip (format nil "*</b>>*www.x.y#&amp;    ~C```***|" #\Tab))
        "nested emphasis next to escaped punctuation")
    (ok (round-trip "***>www.x.y|)x@y.z***1." :extensions md:+gfm-extensions+)
        "GFM autolink before a closing delimiter")
    (ok (round-trip (format nil "&#10;www.x.y#~%~C<!-->&amp;" #\Tab) :html t)
        "inline HTML after a soft break")
    (ok (round-trip "***#*<!--></b>*)***") "three nested openers")
    (ok (round-trip (format nil "1.~%~C<!-->|" #\Tab) :html t)
        "leading space in a list item's HTML block")))

(deftest writer-text-escape-is-linear
  (flet ((write-time (n)
           (let ((ast (list (list :paragraph (list (make-string n :initial-element #\a))))))
             (%seconds (lambda () (md:write-markdown ast))))))
    (let ((t1 (write-time 20000))
          (t8 (write-time 160000)))
      (ok (< t8 (+ 1/20 (* 20 t1))) (format nil "~,3F s → ~,3F s" t1 t8)))))
