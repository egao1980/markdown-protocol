(in-package #:markdown-protocol)

;;; ------------------------------------------------------------------
;;; Markdown: CommonMark 0.31.2 plus GFM extensions (tables,
;;; strikethrough, autolinks, task lists, footnotes). Block structure in
;;; block.lisp, inlines in inline.lisp, GFM autolinks in autolink.lisp,
;;; the Markdown writer in writer.lisp. The spec corpora in tests/corpus
;;; are the rules.
;;;
;;; Options (keywords of PARSE-MARKDOWN):
;;;  - :HTML    T → raw HTML blocks and inlines are kept as (:html-block s)
;;;             and (:html s); NIL (default) → they are not recognised and
;;;             stay text (markdown-it's html: false).
;;;  - :TITLES  T → (:link url inlines title) / (:image url alt title) when
;;;             the link has a title; NIL (default) → titles are dropped and
;;;             links keep their 2-argument shape.
;;;  - :EXTENSIONS  a subset of +GFM-EXTENSIONS+; default (:table
;;;             :strikethrough). NIL → plain CommonMark.
;;;  - :MAX-NESTING  default *MARKDOWN-MAX-NESTING* (100): block containers
;;;             deeper than this, and emphasis / links nested deeper inside
;;;             one block, are left as their source text.
;;;
;;; Parse time is linear in the input on every input (cl-stack#892 review).

(defparameter +gfm-extensions+ '(:table :strikethrough :autolink :task-list :footnote)
  "Every GFM extension PARSE-MARKDOWN knows.")

(defparameter +default-extensions+ '(:table :strikethrough))

(defvar *code-metadata* nil)

(defun %lines-string (node)
  (format nil "~{~A~^~%~}" (reverse (node-lines node))))

(defun %task-split (s)
  "S starting with a task marker \"[ ]\" / \"[x]\" plus whitespace →
(values checked rest), else NIL."
  (when (and (>= (length s) 4) (char= (char s 0) #\[) (char= (char s 2) #\])
             (member (char s 1) '(#\Space #\x #\X))
             (whitespace-char-p (char s 3)))
    (values (char/= (char s 1) #\Space) (subseq s 4))))

(defun %item->ast (item)
  (let ((kids (node-children item)))
    (if (and (ext-p :task-list) kids (eq (node-type (first kids)) :paragraph))
        (multiple-value-bind (checked rest) (%task-split (%lines-string (first kids)))
          (if rest
              (cons (list :paragraph (cons (list :checkbox checked) (inline-ast rest)))
                    (%blocks->ast (rest kids)))
              (%blocks->ast kids)))
        (%blocks->ast kids))))

(defun %blocks->ast (nodes)
  (loop for n in nodes
        for b = (%block->ast n)
        when b collect b))

(defun %block->ast (n)
  (ecase (node-type n)
    (:paragraph (list :paragraph (inline-ast (%lines-string n))))
    (:heading (list :heading (node-level n) (inline-ast (%lines-string n))))
    (:thematic-break (list :thematic-break))
    (:code-block
     (let* ((info (node-info n))
            (lang (and info (plusp (length info))
                       (subseq info 0 (position-if #'whitespace-char-p info)))))
       (let ((block (list :code-block lang (reverse (node-lines n)))))
         (if *code-metadata*
             (append block (if (node-fenced n)
                               (list :style :fenced :info info)
                               (list :style :indented)))
             block))))
    (:html-block (list :html-block (%lines-string n)))
    (:block-quote (list :block-quote (%blocks->ast (node-children n))))
    (:list
     (let ((items (mapcar #'%item->ast (node-children n))))
       (if (eq (node-list-type n) :bullet)
           (list :bullet-list (node-tight n) items)
           (list :ordered-list (node-start n) (node-delimiter n) (node-tight n) items))))
    (:table
     (let ((k (length (node-header n))))
       (list :table (node-aligns n)
             (mapcar #'inline-ast (node-header n))
             (mapcar (lambda (row)
                       (loop for i below k
                             collect (inline-ast (or (nth i row) ""))))
                     (reverse (node-rows n))))))
    (:footnote nil)))

(defun %footnotes-block ()
  "(:footnotes ((label n blocks) …)) in reference order, or NIL."
  (let ((order (car *footnote-order*)) (out '()) (i 0))
    ;; Footnote bodies may reference more footnotes: ORDER grows as we go.
    (loop while (< i (fill-pointer order))
          do (let* ((key (aref order i))
                    (def (gethash key *footmap*)))
               (push (list (node-label def) (1+ i) (%blocks->ast (node-children def))) out)
               (incf i)))
    (and out (list :footnotes (nreverse out)))))

(defun parse-markdown-document (string &key html titles code-metadata (extensions +default-extensions+)
                                         (max-nesting *markdown-max-nesting*))
  "Parse STRING like PARSE-MARKDOWN. → (values blocks open-fence).
OPEN-FENCE is (char . length) when a top-level fenced code block runs
unclosed to the end of STRING, else NIL: a streaming reader uses it to tell
a partial closing fence from text. A non-string → TYPE-ERROR."
  (check-type string string)
  (check-type extensions list)
  (check-type max-nesting (integer 1))
  (let ((*code-metadata* code-metadata) (*html* html) (*titles* titles) (*extensions* extensions)
        (*max-nesting* max-nesting)
        (*open-fence* nil)
        (*refmap* (make-hash-table :test 'equal))
        (*footmap* (make-hash-table :test 'equal))
        (*footnote-order* (cons (make-array 0 :adjustable t :fill-pointer 0)
                                (make-hash-table :test 'equal))))
    (let* ((doc (parse-block-tree string))
           (blocks (%blocks->ast (node-children doc)))
           (notes (and (ext-p :footnote) (%footnotes-block))))
      (values (if notes (append blocks (list notes)) blocks) *open-fence*))))

(defun parse-markdown (string &rest options &key html titles extensions code-metadata max-nesting)
  "Parse STRING (CommonMark 0.31.2 + the GFM EXTENSIONS) → a list of blocks.
A non-string → TYPE-ERROR. Never signals on any string. Options: see the
header of markdown.lisp.

Blocks:  (:paragraph inlines) (:heading level inlines) (:thematic-break)
         (:code-block language lines &rest metadata) ; :code-metadata t retains :style and fenced :info
         (:html-block string)               ; :html t
         (:block-quote blocks)
         (:bullet-list tight items)          ; items: list of block lists
         (:ordered-list start delimiter tight items)   ; delimiter #\\. or #\\)
         (:table alignments header rows)     ; alignment :left :right :center NIL;
                                             ; header: cells; rows: lists of cells;
                                             ; a cell is a list of inlines
         (:footnotes ((label n blocks) …))   ; last block; :footnote extension
Inlines: string  (:emph inlines) (:strong inlines) (:strike inlines)
         (:code string) (:link url inlines [title]) (:image url alt-inlines [title])
         (:html string)                      ; :html t
         (:soft-break) (:hard-break)
         (:checkbox checked)                 ; first inline of a task item
         (:footnote-ref label n)             ; n: 1-based reference order
Adjacent strings are merged and empty strings dropped, so results compare
with EQUAL."
  (declare (ignore html titles extensions code-metadata max-nesting))
  (check-type string string)
  (values (apply #'parse-markdown-document string options)))
