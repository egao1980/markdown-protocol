(in-package #:markdown-protocol)

;;; Markdown writer: the AST back to CommonMark (+ GFM) text that parses to
;;; the same AST. Text is backslash-escaped where it could start syntax;
;;; code blocks are always fenced; bullets alternate - / + between adjacent
;;; lists; thematic breaks are ***.

(defvar *in-table* nil "True while writing a table cell (| is escaped in code too).")

(defvar *preserve-code-style* t)

;;; Inlines

(defvar *escape-hash* nil "True while writing ATX heading text: every # in text is escaped.")

(defun %line-start-escape-p (s i line-start)
  "True when S[I] must be escaped because it starts a line. LINE-START: the
line starts at S[0] and S[0..I) are digits."
  (and line-start
       (let ((c (char s i)))
         (or (find c "#+-=>")
             (and (find c ".)") (plusp i))))))

(defun %write-text (s out at-line-start &key bang-before-bracket protect-first protect-last)
  "S escaped. BANG-BEFORE-BRACKET: a link follows, so a final ! is escaped."
  (let ((n (length s))
        (digits t))                     ; S[0..I) are all digits (#8: no SUBSEQ per char)
    (dotimes (i n)
      (let ((c (char s i))
            (line-start (and at-line-start digits)))
        (cond ((and (or (and protect-first (zerop i))
                        (and protect-last (= i (1- n))))
                    (not (unicode-punctuation-p c))
                    (not (unicode-whitespace-p c)))
               (format out "&#~D;" (char-code c)))
              ((find c "\\`*[]<&~|!")
               (if (and (char= c #\!) (not (eql (%char-at s (1+ i)) #\[))
                        (not (and bang-before-bracket (= i (1- n)))))
                   (write-char c out)
                   (progn (write-char #\\ out) (write-char c out))))
              ((char= c #\_)
               (unless (and (ascii-alnum-p (%char-at s (1- i))) (ascii-alnum-p (%char-at s (1+ i))))
                 (write-char #\\ out))
               (write-char c out))
              ((or (char= c #\Newline) (char= c #\Return)
                   (and line-start (zerop i) (space-or-tab-p c)))
               (format out "&#~D;" (char-code c)))
              ((or (%line-start-escape-p s i line-start)
                   (and *escape-hash* (char= c #\#)))
               (write-char #\\ out) (write-char c out))
              (t (write-char c out)))
        (setf digits (and digits (ascii-digit-p c)))))))

(defun %backtick-run-max (s ch)
  (let ((best 0) (run 0))
    (loop for c across s
          do (if (char= c ch) (setf best (max best (incf run))) (setf run 0)))
    best))

(defun %write-code-span (s out)
  (let* ((s (if *in-table*
                (with-output-to-string (o)
                  (loop for c across s do (when (char= c #\|) (write-char #\\ o)) (write-char c o)))
                s))
         (fence (make-string (1+ (%backtick-run-max s #\`)) :initial-element #\`))
         (n (length s))
         (pad (and (plusp n)
                   (or (char= (char s 0) #\`) (char= (char s (1- n)) #\`)
                       (and (char= (char s 0) #\Space) (char= (char s (1- n)) #\Space)
                            (find #\Space s :test-not #'char=))))))
    (write-string fence out)
    (when pad (write-char #\Space out))
    (write-string s out)
    (when pad (write-char #\Space out))
    (write-string fence out)))

(defun %write-destination (url out)
  (if (or (zerop (length url))
          (find-if (lambda (c) (or (<= (char-code c) 32) (find c "<>"))) url)
          (/= (count #\( url) (count #\) url)))
      (progn (write-char #\< out)
        (loop for c across url
              do (cond ((member c '(#\Newline #\Return))
                        ;; no line ending inside <...>; an entity decodes to it
                        (format out "&#~D;" (char-code c)))
                       (t (when (find c "<>\\&") (write-char #\\ out))
                          (write-char c out))))
        (write-char #\> out))
      (loop for c across url
            do (when (find c "()\\&") (write-char #\\ out)) (write-char c out))))

(defun %write-title (title out)
  (write-string " \"" out)
  (loop for c across title
        do (when (find c "\"\\&") (write-char #\\ out)) (write-char c out))
  (write-char #\" out))

(defun %delim-for (kind parent previous)
  "Alternate emphasis markers so adjacent or nested runs stay separate."
  (case kind
    (:strike #\~)
    ((:emph :strong) (if (or (eql parent #\*) (eql previous #\*)) #\_ #\*))))

(defun %protect-flank-p (node delimiter side)
  "A punctuation edge inside emphasis needs punctuation outside, too.
Write a neighboring word character as a reference, whose & or ; supplies
that punctuation. Underscores also need this between words."
  (when delimiter
    (let ((edge (if (eq side :start) (first (second node)) (car (last (second node))))))
      (or (char= delimiter #\_)
          (not (stringp edge))
          (zerop (length edge))
          (let ((ch (char edge (if (eq side :start) 0 (1- (length edge))))))
            (or (unicode-punctuation-p ch) (unicode-whitespace-p ch)))))))

(defun %merge-opening-p (node width run more)
  "Keep a triple opener together. Splitting it into alternating runs can
make the last marker close the first. A sole strong child also combines
with its parent, as in ***text***."
  (let ((kind (first node))
        (child (first (second node))))
    (if more
        (or (= (+ run width) 3)
            (and (eq kind :emph) (consp child) (eq (first child) :emph)))
        (eq kind :strong))))

(defun %write-inlines (inlines out &key (at-line-start t) parent (run 0))
  "Write INLINES inside the PARENT delimiter, returning true at a line start."
  (loop with previous and previous-marker
        for (x . more) on inlines
        for kind = (if (stringp x) :text (first x))
        for next = (first more)
        for next-kind = (and (consp next) (first next))
        for width = (if (eq kind :emph) 1 2)
        for merge = (and (null previous) (member parent '(#\* #\_))
                         (member kind '(:emph :strong))
                         (%merge-opening-p x width run more))
        for marker = (if merge parent (%delim-for kind parent previous-marker))
        do (ecase kind
             (:text
              (%write-text x out at-line-start
                           :bang-before-bracket (member next-kind '(:link :footnote-ref))
                           :protect-first (%protect-flank-p previous previous-marker :end)
                           :protect-last (%protect-flank-p next (%delim-for next-kind parent nil) :start)))
             ((:emph :strong :strike)
              (let ((delim (make-string width :initial-element marker)))
                (write-string delim out)
                (%write-inlines (second x) out :at-line-start nil :parent marker
                                               :run (if merge (+ run width) width))
                (write-string delim out)))
             (:code (%write-code-span (second x) out))
             (:html
              ;; Four spaces continue the paragraph without opening an HTML block.
              (when (and previous at-line-start (%html-block-start (second x) 0))
                (write-string "    " out))
              (write-string (second x) out))
             (:soft-break (terpri out))
             (:hard-break (write-char #\\ out) (terpri out))
             (:checkbox (write-string (if (second x) "[x] " "[ ] ") out))
             (:footnote-ref (format out "[^~A]" (second x)))
             ((:link :image)
              (destructuring-bind (url inner &optional title) (rest x)
                (write-string (if (eq kind :image) "![" "[") out)
                (%write-inlines inner out :at-line-start nil)
                (write-string "](" out)
                (%write-destination url out)
                (when title (%write-title title out))
                (write-char #\) out))))
           (setf previous x
                 previous-marker marker
                 at-line-start (member kind '(:soft-break :hard-break))))
  at-line-start)

(defun %inline-string (inlines &rest keys)
  (with-output-to-string (out) (apply #'%write-inlines inlines out keys)))

;;; Blocks → strings (no trailing newline)

(defun %prefix-lines (s first rest &optional (empty rest))
  "S with FIRST before its first line and REST before later non-empty ones;
empty later lines get EMPTY trimmed."
  (with-output-to-string (out)
    (loop for (line . more) on (split-lines* s)
          for i from 0
          do (cond ((zerop i) (write-string (if (plusp (length line)) first (string-right-trim " " first)) out))
                   ((plusp (length line)) (write-string rest out))
                   (t (write-string (string-right-trim " " empty) out)))
             (write-string line out)
             (when more (terpri out)))))

(defun split-lines* (s)
  "S split at every LF (an empty string → one empty line)."
  (loop with start = 0
        for p = (position #\Newline s :start start)
        collect (subseq s start p)
        while p do (setf start (1+ p))))

(defun %write-code-block (info lines)
  (let* ((body (format nil "~{~A~^~%~}" lines))
         (ch (if (and info (find #\` info)) #\~ #\`))
         (fence (make-string (max 3 (1+ (%backtick-run-max body ch))) :initial-element ch)))
    (with-output-to-string (out)
      (write-string fence out)
      (when info
        (loop for c across info
              for i from 0
              do (cond ((and (whitespace-char-p c)
                             (or (zerop i) (= i (1- (length info)))
                                 (member c '(#\Return #\Newline))))
                        (format out "&#~D;" (char-code c)))
                       (t (when (find c "\\&`~") (write-char #\\ out))
                          (write-char c out)))))
      (terpri out)
      (dolist (l lines) (write-string l out) (terpri out))
      (write-string fence out))))

(defun %has-break-p (inlines)
  "True when INLINES hold a soft or hard line break, at any depth."
  (some (lambda (x)
          (and (consp x)
               (or (member (first x) '(:soft-break :hard-break))
                   (and (member (first x) '(:emph :strong :strike)) (%has-break-p (second x)))
                   (and (member (first x) '(:link :image)) (%has-break-p (third x))))))
        inlines))

(defun %drop-hard-breaks (inlines)
  "INLINES without hard breaks: an ATX heading has no way to write one."
  (loop for x in inlines
        unless (equal x '(:hard-break))
          collect (cond ((atom x) x)
                        ((member (first x) '(:emph :strong :strike))
                         (list (first x) (%drop-hard-breaks (second x))))
                        ((member (first x) '(:link :image))
                         (list* (first x) (second x) (%drop-hard-breaks (third x)) (cdddr x)))
                        (t x))))

(defun %write-heading (level inlines)
  "Setext when a level 1-2 heading holds a line break (a hard break included,
#8); else ATX, with # escaped in text only, never in code spans (#8)."
  (if (and (<= level 2) (%has-break-p inlines))
      (format nil "~A~%~A" (%inline-string inlines)
              (make-string 3 :initial-element (if (= level 1) #\= #\-)))
      (let ((text (let ((*escape-hash* t))
                    (%inline-string (%drop-hard-breaks inlines) :at-line-start nil))))
        (format nil "~A~@[ ~A~]" (make-string level :initial-element #\#)
                (and (plusp (length text)) text)))))

(defun %write-paragraph (inlines)
  "A paragraph whose first line would start an HTML block (it begins with
inline HTML) gets an unused link reference definition line first: the HTML
line then continues that paragraph, as it did in the source (#8). The writer
never writes reference links, so the definition changes nothing."
  (let ((text (%inline-string inlines)))
    (if (and (consp (first inlines)) (eq (first (first inlines)) :html)
             (%html-block-start (subseq text 0 (position #\Newline text)) 0))
        (format nil "[_]: _~%~A" text)
        text)))

(defun %write-table (aligns header rows)
  (let ((*in-table* t))
    (flet ((row (cells)
             (format nil "|~{ ~A |~}" (mapcar (lambda (c) (%inline-string c :at-line-start nil)) cells))))
      (format nil "~A~%|~{ ~A |~}~{~%~A~}"
              (row header)
              (mapcar (lambda (a) (case a (:left ":--") (:right "--:") (:center ":-:") (t "---"))) aligns)
              (mapcar #'row rows)))))

(defun %write-items (markers tight items before-indented-code)
  (format nil (if tight "~{~A~^~%~}" "~{~A~^~%~%~}")
          (loop for (item . more) on items
                for marker in markers
                for m = (if (and before-indented-code (null more))
                            (concatenate 'string marker "   ")
                            marker)
                collect (let* ((body (%write-blocks item tight))
                               (indent (make-string (length m) :initial-element #\Space)))
                          (cond ((zerop (length body)) (string-right-trim " " m))
                                ;; After a marker, spaces would become part of its padding.
                                ((and (eq (caar item) :html-block) (space-or-tab-p (char body 0)))
                                 (format nil "~A~%~A" (string-right-trim " " m)
                                         (%prefix-lines body indent indent "")))
                                (t (%prefix-lines body m indent "")))))))

(defun %write-block (b prev &optional before-indented-code)
  (ecase (first b)
    (:paragraph (%write-paragraph (second b)))
    (:heading (%write-heading (second b) (third b)))
    (:thematic-break "***")
    (:code-block (destructuring-bind (lang lines &key info style) (rest b)
                   (if (and *preserve-code-style* (eq style :indented))
                       (format nil "~{    ~A~^~%~}" lines)
                       (%write-code-block (or info
                                              ;; an empty language came from a blank info string
                                              (if (equal lang "") " " lang))
                                          lines))))
    (:html-block (second b))
    (:block-quote (%prefix-lines (%write-blocks (second b) nil) "> " "> " ">"))
    (:bullet-list
     (destructuring-bind (tight items) (rest b)
       (let ((m (if (and prev (eq (first prev) :bullet-list)
                         (char= (char (%write-block prev nil) 0) #\-))
                    "+ " "- ")))
         (%write-items (loop repeat (length items) collect m) tight items before-indented-code))))
    (:ordered-list
     (destructuring-bind (start delim tight items) (rest b)
       (%write-items (loop for k from start repeat (length items) collect (format nil "~D~C " k delim))
                     tight items before-indented-code)))
    (:table (apply #'%write-table (rest b)))
    (:footnotes
     (format nil "~{~A~^~%~%~}"
             (loop for (label nil blocks) in (second b)
                   collect (%prefix-lines (%write-blocks blocks nil)
                                          (format nil "[^~A]: " label) "    " ""))))))

(defun %write-blocks (blocks tight)
  (format nil (if tight "~{~A~^~%~}" "~{~A~^~%~%~}")
          (loop for (b next) on blocks
                for prev = nil then cur
                for cur = b
                for pad-list = (and *preserve-code-style*
                                    (member (first b) '(:bullet-list :ordered-list))
                                    (eq (first next) :code-block)
                                    (eq (getf (cdddr next) :style) :indented))
                for text = (%write-block b prev pad-list)
                ;; Keep the following code outside the last item's continuation indent.
                collect (if pad-list (%prefix-lines text "   " "   " "") text))))

(defun write-markdown (blocks &optional stream &key (preserve-code-style t))
  "BLOCKS (the PARSE-MARKDOWN AST) as Markdown text that parses back to
BLOCKS (with the options that made them). → a string when STREAM is NIL,
else writes to STREAM and returns BLOCKS."
  (check-type blocks list)
  (let* ((*preserve-code-style* preserve-code-style) (text (%write-blocks blocks nil)))
    (when (plusp (length text)) (setf text (format nil "~A~%" text)))
    (if stream
        (progn (write-string text stream) blocks)
        text)))
