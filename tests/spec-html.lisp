(in-package #:markdown-protocol/tests)

;;; The AST as HTML in the reference renderers' exact shape (commonmark.js /
;;; cmark-gfm), so the spec corpora compare as strings. Test-only: real
;;; HTML output is html-markdown's job.

(defvar *flavour* :cmark
  ":cmark (commonmark.js / cmark-gfm) or :markdown-it (markdown-it-py with
mdit-py-plugins footnote + tasklists).")

(defvar *ref-counts* nil "markdown-it: footnote number → references so far.")

(defun %mdit-p () (eq *flavour* :markdown-it))

(defun %esc (string out)
  (loop for ch across string
        do (case ch
             (#\& (write-string "&amp;" out))
             (#\< (write-string "&lt;" out))
             (#\> (write-string "&gt;" out))
             (#\" (write-string "&quot;" out))
             (t (write-char ch out)))))

(defun %url (url out)
  "URL percent-encoded like mdurl.encode (keeps %XX and ;/?:@&=+$,-_.!~*'()#),
then escaped."
  (let ((n (length url)))
    (loop for i from 0 below n
          for ch = (char url i)
          do (cond ((and (char= ch #\%) (< (+ i 2) n)
                         (digit-char-p (char url (+ i 1)) 16)
                         (digit-char-p (char url (+ i 2)) 16))
                    (write-char ch out))
                   ((and (< (char-code ch) 128)
                         (or (alphanumericp ch) (find ch ";/?:@&=+$,-_.!~*'()#")))
                    (if (char= ch #\&) (write-string "&amp;" out) (write-char ch out)))
                   (t (loop for b across (stack-encoding:encode (string ch))
                            do (format out "%~2,'0X" b)))))))

(defun %plain (inlines out)
  (dolist (x inlines)
    (if (stringp x)
        (%esc x out)
        (case (first x)
          ((:emph :strong :strike) (%plain (second x) out))
          ((:code :html) (%esc (second x) out))
          ((:link :image) (%plain (third x) out))
          (:soft-break (write-char #\Newline out))
          (:hard-break (write-char #\Newline out))
          (:footnote-ref (format out "[~A]" (third x)))))))

(defun %inlines (inlines out)
  (dolist (x inlines)
    (if (stringp x)
        (%esc x out)
        (ecase (first x)
          (:emph (write-string "<em>" out) (%inlines (second x) out) (write-string "</em>" out))
          (:strong (write-string "<strong>" out) (%inlines (second x) out) (write-string "</strong>" out))
          (:strike (format out "<~A>" (if (%mdit-p) "s" "del"))
           (%inlines (second x) out)
           (format out "</~A>" (if (%mdit-p) "s" "del")))
          (:code (write-string "<code>" out) (%esc (second x) out) (write-string "</code>" out))
          (:html (write-string (second x) out))
          (:soft-break (write-char #\Newline out))
          (:hard-break (format out "<br />~%"))
          (:checkbox (if (%mdit-p)
                         (format out "<input class=\"task-list-item-checkbox\" ~:[~;checked=\"checked\" ~]disabled=\"disabled\" type=\"checkbox\"> "
                                 (second x))
                         (format out "<input ~:[~;checked=\"\" ~]disabled=\"\" type=\"checkbox\"> "
                                 (second x))))
          (:footnote-ref
           (destructuring-bind (label n) (rest x)
             (declare (ignore label))
             (if (%mdit-p)
                 (let ((k (shiftf (gethash n *ref-counts* 0) (1+ (gethash n *ref-counts* 0)))))
                   (format out "<sup class=\"footnote-ref\"><a href=\"#fn~D\" id=\"fnref~D~@[:~D~]\">[~D~@[:~D~]]</a></sup>"
                           n n (and (plusp k) k) n (and (plusp k) k)))
                 (format out "<sup class=\"footnote-ref\"><a href=\"#fn-~D\" id=\"fnref-~D\" data-footnote-ref>~D</a></sup>"
                         n n n))))
          (:link
           (destructuring-bind (url inner &optional title) (rest x)
             (write-string "<a href=\"" out) (%url url out) (write-char #\" out)
             (when title (write-string " title=\"" out) (%esc title out) (write-char #\" out))
             (write-char #\> out) (%inlines inner out) (write-string "</a>" out)))
          (:image
           (destructuring-bind (url alt &optional title) (rest x)
             (write-string "<img src=\"" out) (%url url out)
             (write-string "\" alt=\"" out) (%plain alt out) (write-char #\" out)
             (when title (write-string " title=\"" out) (%esc title out) (write-char #\" out))
             (write-string " />" out)))))))

(defun %cr (out)
  "A newline unless the output is empty or already ends with one."
  (fresh-line out))

(defun %blocks (blocks out &optional tight)
  (dolist (b blocks) (%block b out tight)))

(defun %block (b out tight)
  (ecase (first b)
    (:paragraph
     (if tight
         (%inlines (second b) out)
         (progn (%cr out) (write-string "<p>" out) (%inlines (second b) out)
                (format out "</p>~%"))))
    (:heading
     (%cr out)
     (format out "<h~D>" (second b)) (%inlines (third b) out) (format out "</h~D>~%" (second b)))
    (:thematic-break (%cr out) (format out "<hr />~%"))
    (:code-block
     (destructuring-bind (lang lines) (rest b)
       (%cr out)
       (write-string "<pre><code" out)
       (when lang (write-string " class=\"language-" out) (%esc lang out) (write-char #\" out))
       (write-char #\> out)
       (dolist (l lines) (%esc l out) (terpri out))
       (format out "</code></pre>~%")))
    (:html-block (%cr out) (write-string (second b) out) (%cr out))
    (:block-quote
     (%cr out) (format out "<blockquote>~%") (%blocks (second b) out) (%cr out)
     (format out "</blockquote>~%"))
    (:bullet-list
     (destructuring-bind (tight items) (rest b)
       (%cr out) (format out "<ul~A>~%" (%task-class items)) (%items items tight out) (format out "</ul>~%")))
    (:ordered-list
     (destructuring-bind (start delim tight items) (rest b)
       (declare (ignore delim))
       (%cr out)
       (format out "<ol~@[ start=\"~D\"~]~A>~%" (and (/= start 1) start) (%task-class items))
       (%items items tight out) (format out "</ol>~%")))
    (:table
     (destructuring-bind (aligns header rows) (rest b)
       (flet ((row (cells tag)
                (format out "<tr>~%")
                (loop for a in aligns
                      for c in cells
                      do (format out (if (%mdit-p) "<~A~@[ style=\"text-align:~(~A~)\"~]>" "<~A~@[ align=\"~(~A~)\"~]>")
                                 tag a)
                         (%inlines c out)
                         (format out "</~A>~%" tag))
                (format out "</tr>~%")))
         (%cr out)
         (format out "<table>~%<thead>~%")
         (row header "th")
         (format out "</thead>~%")
         (when rows
           (format out "<tbody>~%")
           (dolist (r rows) (row r "td"))
           (format out "</tbody>~%"))
         (format out "</table>~%"))))
    (:footnotes
     (when (%mdit-p) (return-from %block (%mdit-footnotes (second b) out)))
     (%cr out)
     (format out "<section class=\"footnotes\" data-footnotes>~%<ol>~%")
     (loop for (nil n blocks) in (second b)
           do (format out "<li id=\"fn-~D\">~%" n)
              (let* ((back (format nil "<a href=\"#fnref-~D\" class=\"footnote-backref\" data-footnote-backref data-footnote-backref-idx=\"~D\" aria-label=\"Back to reference ~D\">↩</a>"
                                   n n n))
                     (last (car (last blocks))))
                (if (eq (first last) :paragraph)
                    (progn (%blocks (butlast blocks) out)
                           (%cr out) (write-string "<p>" out) (%inlines (second last) out)
                           (format out " ~A</p>~%" back))
                    (progn (%blocks blocks out) (%cr out) (format out "~A~%" back))))
              (format out "</li>~%"))
     (format out "</ol>~%</section>~%"))))

(defun %task-item-p (item)
  (and (eq (first (first item)) :paragraph)
       (let ((x (first (second (first item))))) (and (consp x) (eq (first x) :checkbox)))))

(defun %task-class (items)
  (if (and (%mdit-p) (some #'%task-item-p items)) " class=\"contains-task-list\"" ""))

(defun %mdit-footnotes (notes out)
  (%cr out)
  (format out "<hr class=\"footnotes-sep\" />~%<section class=\"footnotes\">~%<ol class=\"footnotes-list\">~%")
  (loop for (nil n blocks) in notes
        for refs = (format nil "~{~A~^ ~}"
                           (loop for k below (max 1 (gethash n *ref-counts* 0))
                                 collect (format nil "<a href=\"#fnref~D~@[:~D~]\" class=\"footnote-backref\">~A</a>"
                                                 n (and (plusp k) k)
                                                 (coerce (list (code-char #x21A9) (code-char #xFE0E)) 'string))))
        for last = (car (last blocks))
        do (format out "<li id=\"fn~D\" class=\"footnote-item\">" n)
           (let ((body (with-output-to-string (o)
                         (if (eq (first last) :paragraph)
                             (progn (%blocks (butlast blocks) o)
                                    (%cr o) (write-string "<p>" o) (%inlines (second last) o)
                                    (format o " ~A</p>~%" refs))
                             (progn (%blocks blocks o) (format o " ~A" refs))))))
             (write-string (string-left-trim '(#\Newline) body) out))
           (format out "</li>~%"))
  (format out "</ol>~%</section>~%"))

(defun %items (items tight out)
  (dolist (item items)
    (write-string (if (and (%mdit-p) (%task-item-p item)) "<li class=\"task-list-item\">" "<li>") out)
    (%blocks item out tight)
    (format out "</li>~%")))

(defun spec-html (blocks)
  "BLOCKS as reference-shaped HTML."
  (let ((*ref-counts* (make-hash-table)))
    (with-output-to-string (out) (%blocks blocks out))))
