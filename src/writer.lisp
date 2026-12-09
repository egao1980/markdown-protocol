(in-package #:markdown-protocol)

;;; Markdown writer: the AST back to CommonMark (+ GFM) text that parses to
;;; the same AST. Text is backslash-escaped where it could start syntax;
;;; code blocks are always fenced; bullets alternate - / + between adjacent
;;; lists; thematic breaks are ***.

(defvar *in-table* nil "True while writing a table cell (| is escaped in code too).")

(defvar *preserve-code-style* t)

;;; Inlines

(defun %line-start-escape-p (s i at-line-start)
  "True when S[I] must be escaped because it starts a line."
  (and at-line-start
       (let ((c (char s i)))
         (or (find c "#+-=>")
             (and (find c ".)") (plusp i) (every #'digit-char-p (subseq s 0 i)))))))

(defun %write-text (s out at-line-start &optional bang-before-bracket)
  "S escaped. BANG-BEFORE-BRACKET: a link follows, so a final ! is escaped."
  (let ((n (length s)))
    (dotimes (i n)
      (let ((c (char s i))
            (line-start (and at-line-start
                             (or (zerop i) (every #'digit-char-p (subseq s 0 i))))))
        (cond ((find c "\\`*[]<&~|!")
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
              ((%line-start-escape-p s i line-start)
               (write-char #\\ out) (write-char c out))
              (t (write-char c out)))))))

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
                   do (when (find c "<>\\&") (write-char #\\ out)) (write-char c out))
             (write-char #\> out))
      (loop for c across url
            do (when (find c "()\\&") (write-char #\\ out)) (write-char c out))))

(defun %write-title (title out)
  (write-string " \"" out)
  (loop for c across title
        do (when (find c "\"\\&") (write-char #\\ out)) (write-char c out))
  (write-char #\" out))

(defun %delim-for (kind parent sole prev-char)
  "* (or **, ~~) unless that would merge with the enclosing delimiter (emph as
the sole child of * emphasis) or a preceding one; then _ (or __)."
  (let ((ch (if (and (not (eq kind :strike))
                     (or (and sole (eq kind :emph) (eql (cdr parent) #\*))
                         (eql prev-char #\*)))
                #\_
                (if (eq kind :strike) #\~ #\*))))
    (values (make-string (if (eq kind :emph) 1 2) :initial-element ch) ch)))

(defun %write-inlines (inlines out &key (at-line-start t) parent)
  "PARENT: (kind . delimiter char) of the enclosing emphasis.
→ true when the output ends at a line start."
  (let ((prev-char nil) (sole (null (rest inlines))))
    (loop for (x . more) on inlines
          do (if (stringp x)
                 (progn (%write-text x out at-line-start
                                     (and more (consp (first more))
                                          (member (first (first more)) '(:link :footnote-ref))))
                        (setf at-line-start nil prev-char nil))
                 (ecase (first x)
                   ((:emph :strong :strike)
                    (multiple-value-bind (d ch)
                        (%delim-for (first x) parent sole prev-char)
                      (write-string d out)
                      (%write-inlines (second x) out :at-line-start nil :parent (cons (first x) ch))
                      (write-string d out)
                      (setf at-line-start nil prev-char ch)))
                   (:code (%write-code-span (second x) out) (setf at-line-start nil prev-char nil))
                   (:html (write-string (second x) out) (setf at-line-start nil prev-char nil))
                   (:soft-break (terpri out) (setf at-line-start t prev-char nil))
                   (:hard-break (write-char #\\ out) (terpri out) (setf at-line-start t prev-char nil))
                   (:checkbox (write-string (if (second x) "[x] " "[ ] ") out)
                    (setf at-line-start nil prev-char nil))
                   (:footnote-ref (format out "[^~A]" (second x)) (setf at-line-start nil prev-char nil))
                   ((:link :image)
                    (destructuring-bind (url inner &optional title) (rest x)
                      (write-string (if (eq (first x) :image) "![" "[") out)
                      (%write-inlines inner out :at-line-start nil)
                      (write-string "](" out)
                      (%write-destination url out)
                      (when title (%write-title title out))
                      (write-char #\) out)
                      (setf at-line-start nil prev-char nil))))))
    at-line-start))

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

(defun %has-soft-break-p (inlines)
  (some (lambda (x)
          (and (consp x)
               (or (eq (first x) :soft-break)
                   (and (member (first x) '(:emph :strong :strike)) (%has-soft-break-p (second x)))
                   (and (member (first x) '(:link :image)) (%has-soft-break-p (third x))))))
        inlines))

(defun %write-heading (level inlines)
  (if (and (<= level 2) (%has-soft-break-p inlines))
      (format nil "~A~%~A" (%inline-string inlines)
              (make-string 3 :initial-element (if (= level 1) #\= #\-)))
      (let ((text (%inline-string (substitute "" '(:hard-break) inlines :test #'equal)
                                  :at-line-start nil)))
        (format nil "~A~@[ ~A~]" (make-string level :initial-element #\#)
                (and (plusp (length text))
                     (with-output-to-string (out)
                       (loop for c across text
                             do (when (char= c #\#) (write-char #\\ out))
                                (write-char c out))))))))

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
                collect (let ((body (%write-blocks item tight)))
                          (if (zerop (length body))
                              (string-right-trim " " m)
                              (%prefix-lines body m (make-string (length m) :initial-element #\Space) ""))))))

(defun %write-block (b prev &optional before-indented-code)
  (ecase (first b)
    (:paragraph (%inline-string (second b)))
    (:heading (%write-heading (second b) (third b)))
    (:thematic-break "***")
    (:code-block (destructuring-bind (lang lines &key info style) (rest b)
                   (if (and *preserve-code-style* (eq style :indented))
                       (format nil "~{    ~A~^~%~}" lines)
                       (%write-code-block (or info lang) lines))))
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
