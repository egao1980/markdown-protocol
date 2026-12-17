(in-package #:markdown-protocol)

;;; Block parser: the CommonMark two-phase algorithm (commonmark.js / cmark
;;; shape). Phase 1 feeds lines through the tree of open blocks; phase 2
;;; (inline.lisp) parses paragraph, heading and cell text with the link
;;; reference definitions collected here.

(defstruct (node (:constructor %make-node (type parent)))
  type parent
  (kids '())                            ; children, newest first
  (open t)
  (lines '())                           ; content lines, newest first
  level setext
  fenced fence-char (fence-length 0) (fence-offset 0) info
  html-type
  list-type bullet-char start delimiter (padding 0) (marker-offset 0) (tight t)
  last-line-blank start-line
  label                                 ; footnote definition
  aligns header rows)                   ; table: header and rows are cell strings

(defvar *open-fence* nil
  "Set to (char . length) when a top-level fenced code block runs unclosed to
the end of the text; returned by PARSE-MARKDOWN-DOCUMENT.")

(defvar *doc*)
(defvar *tip*)
(defvar *oldtip*)
(defvar *line*)
(defvar *line-number*)
(defvar *offset*)
(defvar *column*)
(defvar *next-nonspace*)
(defvar *next-nonspace-column*)
(defvar *indent*)
(defvar *indented*)
(defvar *blank*)
(defvar *partial-tab*)
(defvar *all-closed*)
(defvar *last-matched*)
(defvar *last-line-length* 0)

(defconstant +code-indent+ 4)
(defun node-children (n) (reverse (node-kids n)))
(defun node-last-child (n) (first (node-kids n)))

(defun node-string (n)
  "N's content lines joined, each followed by a newline."
  (format nil "~{~A~%~}" (reverse (node-lines n))))

(defun %peek (&optional (i *offset*))
  (and (< i (length *line*)) (char *line* i)))

(defun %rest-line (&optional (i *offset*)) (subseq *line* (min i (length *line*))))

;;; Offsets and columns (tabs: 4-column stops; a tab may be partly consumed)

(defun %find-next-nonspace ()
  (let ((i *offset*) (cols *column*) (n (length *line*)))
    (loop while (< i n)
          do (case (char *line* i)
               (#\Space (incf i) (incf cols))
               (#\Tab (incf i) (incf cols (- 4 (mod cols 4))))
               (t (return))))
    (setf *blank* (>= i n)
          *next-nonspace* i
          *next-nonspace-column* cols
          *indent* (- cols *column*)
          *indented* (>= *indent* +code-indent+))))

(defun %advance-next-nonspace ()
  (setf *offset* *next-nonspace* *column* *next-nonspace-column* *partial-tab* nil))

(defun %advance-offset (count columns)
  (let ((n (length *line*)))
    (loop while (and (> count 0) (< *offset* n))
          do (if (char= (char *line* *offset*) #\Tab)
                 (let ((to-tab (- 4 (mod *column* 4))))
                   (if columns
                       (let ((adv (min to-tab count)))
                         (setf *partial-tab* (> to-tab count))
                         (incf *column* adv)
                         (unless *partial-tab* (incf *offset*))
                         (decf count adv))
                       (progn (setf *partial-tab* nil)
                              (incf *column* to-tab) (incf *offset*) (decf count))))
                 (progn (setf *partial-tab* nil)
                        (incf *offset*) (incf *column*) (decf count))))))

(defun %add-line ()
  (let ((prefix ""))
    (when *partial-tab*
      (incf *offset*)
      (setf prefix (make-string (- 4 (mod *column* 4)) :initial-element #\Space)))
    (push (concatenate 'string prefix (%rest-line)) (node-lines *tip*))))

;;; Tree operations

(defun %can-contain (parent type)
  (case (node-type parent)
    ((:document :block-quote :item :footnote) (not (eq type :item)))
    (:list (eq type :item))
    (t nil)))

(defun %depth (n) (loop for p = (node-parent n) then (node-parent p) while p count t))

(defun %finalize (block)
  (let ((parent (node-parent block)))
    (setf (node-open block) nil)
    (%finalize-block block)
    (setf *tip* parent)))

(defun %add-child (type)
  (loop until (%can-contain *tip* type) do (%finalize *tip*))
  (let ((child (%make-node type *tip*)))
    (setf (node-start-line child) *line-number*)
    (push child (node-kids *tip*))
    (setf *tip* child)))

(defun %unlink (n)
  (let ((p (node-parent n)))
    ;; N is nearly always the newest child: pop it instead of a REMOVE (#6).
    (if (eq n (first (node-kids p)))
        (pop (node-kids p))
        (setf (node-kids p) (remove n (node-kids p))))))

(defun %close-unmatched-blocks ()
  (unless *all-closed*
    (loop until (eq *oldtip* *last-matched*)
          do (let ((parent (node-parent *oldtip*)))
               (%finalize *oldtip*)
               (setf *oldtip* parent)))
    (setf *all-closed* t)))

;;; Finalizing

(defun %ends-with-blank-line (n)
  (loop while n
        do (when (node-last-line-blank n) (return-from %ends-with-blank-line t))
           (if (member (node-type n) '(:list :item))
               (setf n (node-last-child n))
               (return nil))))

(defun %finalize-block (b)
  (case (node-type b)
    (:paragraph
     (let ((s (node-string b)) (off 0) (defs nil))
       (loop while (and (< off (length s)) (char= (char s off) #\[))
             do (let ((k (parse-reference s off)))
                  (if (plusp k)
                      (setf off (+ off k) defs t)
                      (return))))
       (when defs
         (setf s (subseq s off))
         (setf (node-lines b) (reverse (split-lines s)))
         (when (every #'whitespace-char-p s) (%unlink b)))))
    (:code-block
     (if (node-fenced b)
         (let ((lines (reverse (node-lines b))))
           (setf (node-info b) (unescape-string (trim-ws (or (first lines) "")))
                 (node-lines b) (reverse (rest lines))))
         (setf (node-lines b)
               (member-if-not (lambda (l) (every #'space-or-tab-p l)) (node-lines b)))))
    (:html-block
     (setf (node-lines b)
           (member-if-not (lambda (l) (every (lambda (c) (char= c #\Space)) l)) (node-lines b))))
    (:list
     (setf (node-tight b) t)
     (loop for (item . more-items) on (node-children b)
           do (when (and (node-last-line-blank item) more-items)
                (setf (node-tight b) nil) (return))
              (loop for (sub . more-subs) on (node-children item)
                    do (when (and (or more-items more-subs) (%ends-with-blank-line sub))
                         (setf (node-tight b) nil) (return)))
              (unless (node-tight b) (return))))
    (:footnote
     (let ((key (normalize-label (node-label b))))
       (unless (gethash key *footmap*) (setf (gethash key *footmap*) b))))))

;;; Line scanners

(defun %thematic-break-p (s i)
  (let ((ch (and (< i (length s)) (char s i))) (count 0))
    (when (member ch '(#\* #\- #\_))
      (loop for j from i below (length s)
            for c = (char s j)
            do (cond ((char= c ch) (incf count))
                     ((space-or-tab-p c))
                     (t (return-from %thematic-break-p nil))))
      (>= count 3))))

(defun %setext-level (s i)
  (let ((ch (and (< i (length s)) (char s i))))
    (when (member ch '(#\= #\-))
      (let ((k (%match-run s i ch)))
        (when (%only-ws-after s (+ i k))
          (if (char= ch #\=) 1 2))))))

;;; HTML block start / end conditions

(defparameter +html-block-tags+
  '("address" "article" "aside" "base" "basefont" "blockquote" "body" "caption"
    "center" "col" "colgroup" "dd" "details" "dialog" "dir" "div" "dl" "dt"
    "fieldset" "figcaption" "figure" "footer" "form" "frame" "frameset" "h1" "h2"
    "h3" "h4" "h5" "h6" "head" "header" "hr" "html" "iframe" "legend" "li" "link"
    "main" "menu" "menuitem" "nav" "noframes" "ol" "optgroup" "option" "p" "param"
    "search" "section" "summary" "table" "tbody" "td" "tfoot" "th" "thead" "title"
    "tr" "track" "ul"))

(defun %search-ci (needle s i)
  (search needle s :start2 (min i (length s)) :test #'char-equal))

(defun %html-block-start (s i)
  "The HTML block type (1–7) of a line whose text starts at S[I], or NIL."
  (when (and (< i (length s)) (char= (char s i) #\<))
    (let ((after (1+ i)))
      (flet ((tag-end-p (j &optional slash-ok)
               (or (>= j (length s))
                   (space-or-tab-p (char s j))
                   (char= (char s j) #\>)
                   (and slash-ok (%prefix-ci-p "/>" s j)))))
        (cond ((loop for tag in '("script" "pre" "style" "textarea")
                     thereis (and (%prefix-ci-p tag s after)
                                  (tag-end-p (+ after (length tag)))))
               1)
              ((%prefix-ci-p "!--" s after) 2)
              ((%prefix-ci-p "?" s after) 3)
              ((and (%prefix-ci-p "!" s after) (ascii-letter-p (%char-at s (1+ after)))) 4)
              ((%prefix-ci-p "![CDATA[" s after) 5)
              ((let* ((start (if (%prefix-ci-p "/" s after) (1+ after) after))
                      (end (or (position-if-not #'ascii-alnum-p s :start start) (length s))))
                 (and (> end start)
                      (member (subseq s start end) +html-block-tags+ :test #'string-equal)
                      (tag-end-p end t)))
               6)
              ((multiple-value-bind (end) (or (match-open-tag s i) (match-closing-tag s i))
                 (and end (%only-ws-after s end)
                      (not (loop for tag in '("script" "pre" "style" "textarea")
                                 thereis (%prefix-ci-p tag s after)))))
               7))))))

(defun %html-block-ends-p (type s i)
  (case type
    (1 (loop for tag in '("</script>" "</pre>" "</style>" "</textarea>")
             thereis (%search-ci tag s i)))
    (2 (search "-->" s :start2 i))
    (3 (search "?>" s :start2 i))
    (4 (position #\> s :start i))
    (5 (search "]]>" s :start2 i))))

;;; List markers

(defun %parse-list-marker (container)
  "Try a list marker at the next nonspace. → list data plist (and moves the
offset past the marker and its padding), or NIL."
  (when (>= *indent* 4) (return-from %parse-list-marker nil))
  (let* ((s *line*) (i *next-nonspace*) (c (%char-at s i))
         type bullet start delim len)
    (cond ((member c '(#\* #\+ #\-))
           (setf type :bullet bullet c len 1))
          ((and c (digit-char-p c))
           (let ((e (or (position-if-not #'digit-char-p s :start i) (length s))))
             (when (and (<= (- e i) 9) (member (%char-at s e) '(#\. #\)))
                        (or (not (eq (node-type container) :paragraph))
                            (= 1 (parse-integer s :start i :end e))))
               (setf type :ordered start (parse-integer s :start i :end e)
                     delim (char s e) len (1+ (- e i)))))))
    (unless type (return-from %parse-list-marker nil))
    (let ((next (%char-at s (+ i len))))
      (unless (or (null next) (space-or-tab-p next)) (return-from %parse-list-marker nil)))
    (when (and (eq (node-type container) :paragraph) (%only-ws-after s (+ i len)))
      (return-from %parse-list-marker nil))
    (let ((marker-offset *indent*) padding)
      (%advance-next-nonspace)
      (%advance-offset len t)
      (let ((start-col *column*) (start-off *offset*))
        (loop do (%advance-offset 1 t)
              while (and (< (- *column* start-col) 5) (space-or-tab-p (%peek))))
        (let ((blank-item (null (%peek)))
              (spaces (- *column* start-col)))
          (if (or (>= spaces 5) (< spaces 1) blank-item)
              (progn (setf padding (1+ len) *column* start-col *offset* start-off
                           *partial-tab* nil)
                     (when (space-or-tab-p (%peek)) (%advance-offset 1 t)))
              (setf padding (+ len spaces)))))
      (list :type type :bullet bullet :start start :delimiter delim
            :padding padding :marker-offset marker-offset))))

(defun %lists-match-p (list data)
  (and (eq (node-list-type list) (getf data :type))
       (eql (node-delimiter list) (getf data :delimiter))
       (eql (node-bullet-char list) (getf data :bullet))))

;;; Tables (GFM)

(defun split-table-row (s)
  "S (a row line) → its cell strings: outer pipes dropped, split at unescaped
pipes, trimmed, \\| → |."
  (let* ((s (trim-ws s)) (n (length s)) (cells '()) (start 0) (i 0))
    (when (and (plusp n) (char= (char s 0) #\|)) (setf start 1 i 1))
    (loop while (< i n)
          do (case (char s i)
               (#\\ (incf i 2))
               (#\| (push (subseq s start i) cells) (setf start (1+ i)) (incf i))
               (t (incf i))))
    (when (or (< start n) (zerop n) (char/= (char s (1- n)) #\|) (= start 0))
      (push (subseq s (min start n)) cells))
    (mapcar (lambda (c)
              (let ((c (trim-ws c)))
                (if (search "\\|" c)
                    (with-output-to-string (out)
                      (loop for k from 0 below (length c)
                            do (unless (and (char= (char c k) #\\) (eql (%char-at c (1+ k)) #\|))
                                 (write-char (char c k) out))))
                    c)))
            (nreverse cells))))

(defun %delimiter-row (s i)
  "Alignments of a delimiter row at S[I], or NIL."
  (let ((line (subseq s i)))
    (when (and (find #\- line)
               (every (lambda (c) (find c "|-: 	")) line))
      (let ((cells (split-table-row line)))
        (when (and cells
                   (every (lambda (c)
                            (let* ((n (length c))
                                   (a (and (plusp n) (char= (char c 0) #\:)))
                                   (b (and (> n 1) (char= (char c (1- n)) #\:)))
                                   (mid (subseq c (if a 1 0) (if b (1- n) n))))
                              (and (plusp (length mid)) (every (lambda (x) (char= x #\-)) mid))))
                          cells))
          (mapcar (lambda (c)
                    (let ((l (char= (char c 0) #\:)) (r (char= (char c (1- (length c))) #\:)))
                      (cond ((and l r) :center) (l :left) (r :right) (t nil))))
                  cells))))))

(defun %try-table (container)
  (when (and (ext-p :table) (eq (node-type container) :paragraph) (not *indented*)
             (node-lines container))
    (let ((aligns (%delimiter-row *line* *next-nonspace*)))
      (when aligns
        (let ((header (split-table-row (first (node-lines container)))))
          (when (= (length header) (length aligns))
            (%close-unmatched-blocks)
            (pop (node-lines container))
            (let ((parent (node-parent container)))
              (if (node-lines container)
                  (%finalize container)
                  (progn (%unlink container) (setf *tip* parent)))
              (let ((table (%add-child :table)))
                (setf (node-aligns table) aligns (node-header table) header)))
            (setf *offset* (length *line*))
            2))))))

;;; Block starts: each → 0 (no), 1 (container started), 2 (leaf started)

(defun %start-block-quote (container)
  (declare (ignore container))
  (when (and (not *indented*) (eql (%peek *next-nonspace*) #\>))
    (%advance-next-nonspace)
    (%advance-offset 1 nil)
    (when (space-or-tab-p (%peek)) (%advance-offset 1 t))
    (%close-unmatched-blocks)
    (%add-child :block-quote)
    1))

(defun %start-atx-heading (container)
  (declare (ignore container))
  (when (and (not *indented*) (eql (%peek *next-nonspace*) #\#))
    (let* ((s *line*) (i *next-nonspace*) (k (%match-run s i #\#)) (e (+ i k)))
      (when (and (<= k 6) (or (>= e (length s)) (space-or-tab-p (char s e))))
        (%advance-next-nonspace)
        (%close-unmatched-blocks)
        (let* ((h (%add-child :heading))
               (text (string-trim '(#\Space #\Tab) (subseq s e)))
               (end (length text)))
          ;; closing sequence: a run of # preceded by a space/tab (or alone)
          (let ((j (or (position #\# text :from-end t :test-not #'char=) -1)))
            (when (and (< j (1- end))
                       (or (< j 0) (space-or-tab-p (char text j))))
              (setf text (string-right-trim '(#\Space #\Tab) (subseq text 0 (1+ j))))))
          (setf (node-level h) k (node-lines h) (list text)))
        (setf *offset* (length s))
        2))))

(defun %start-fence (container)
  (declare (ignore container))
  (unless *indented*
    (let* ((s *line*) (i *next-nonspace*) (c (%char-at s i)))
      (when (member c '(#\` #\~))
        (let ((k (%match-run s i c)))
          (when (and (>= k 3) (not (and (char= c #\`) (find #\` s :start (+ i k)))))
            (%close-unmatched-blocks)
            (let ((b (%add-child :code-block)))
              (setf (node-fenced b) t (node-fence-char b) c (node-fence-length b) k
                    (node-fence-offset b) *indent*))
            (%advance-next-nonspace)
            (%advance-offset k nil)
            2))))))

(defun %start-html-block (container)
  (when (and *html* (not *indented*) (eql (%peek *next-nonspace*) #\<))
    (let ((type (%html-block-start *line* *next-nonspace*)))
      (when (and type
                 (or (< type 7)
                     (not (or (eq (node-type container) :paragraph)
                              (and (not *all-closed*) (not *blank*)
                                   (eq (node-type *tip*) :paragraph))))))
        (%close-unmatched-blocks)
        (setf (node-html-type (%add-child :html-block)) type)
        2))))

(defun %start-setext-heading (container)
  (when (and (not *indented*) (eq (node-type container) :paragraph))
    (let ((level (%setext-level *line* *next-nonspace*)))
      (when level
        (%close-unmatched-blocks)
        ;; reference definitions at the paragraph start are not heading text
        (let ((s (node-string container)) (off 0) (k 0))
          (progn
            (loop while (and (< off (length s)) (char= (char s off) #\[)
                             (plusp (setf k (parse-reference s off))))
                  do (incf off k))
            (setf s (subseq s off)))
          (when (plusp (length (trim-ws s)))
            (let ((parent (node-parent container)))
              (%unlink container)
              (setf *tip* parent)
              (let ((h (%add-child :heading)))
                (setf (node-level h) level (node-setext h) t
                      (node-lines h) (reverse (split-lines s)))))
            (setf *offset* (length *line*))
            2))))))

(defun %start-thematic-break (container)
  (declare (ignore container))
  (when (and (not *indented*) (%thematic-break-p *line* *next-nonspace*))
    (%close-unmatched-blocks)
    (%add-child :thematic-break)
    (setf *offset* (length *line*))
    2))

(defun %start-list-item (container)
  (when (or (not *indented*) (eq (node-type container) :list))
    (let ((data (%parse-list-marker container)))
      (when data
        (%close-unmatched-blocks)
        (unless (and (eq (node-type *tip*) :list) (%lists-match-p *tip* data))
          (let ((l (%add-child :list)))
            (setf (node-list-type l) (getf data :type) (node-bullet-char l) (getf data :bullet)
                  (node-start l) (getf data :start) (node-delimiter l) (getf data :delimiter))))
        (let ((item (%add-child :item)))
          (setf (node-padding item) (getf data :padding)
                (node-marker-offset item) (getf data :marker-offset)))
        1))))

(defun %start-indented-code (container)
  (declare (ignore container))
  (when (and *indented* (not (eq (node-type *tip*) :paragraph)) (not *blank*))
    (%advance-offset +code-indent+ t)
    (%close-unmatched-blocks)
    (%add-child :code-block)
    2))

(defun %start-footnote (container)
  (declare (ignore container))
  (when (and (ext-p :footnote) (not *indented*) (eql (%peek *next-nonspace*) #\[)
             (eql (%peek (1+ *next-nonspace*)) #\^))
    (let* ((s *line*) (start (+ 2 *next-nonspace*))
           (end (position-if (lambda (c) (member c '(#\] #\Space #\Tab))) s :start start)))
      (when (and end (> end start) (char= (char s end) #\]) (eql (%char-at s (1+ end)) #\:))
        (%advance-next-nonspace)
        (%advance-offset (- (+ end 2) *offset*) nil)
        (loop while (space-or-tab-p (%peek)) do (%advance-offset 1 nil))
        (%close-unmatched-blocks)
        (setf (node-label (%add-child :footnote)) (subseq s start end))
        1))))

(defparameter +block-starts+
  '(%start-block-quote %start-atx-heading %start-fence %start-html-block
    %start-setext-heading %start-thematic-break %start-footnote %start-list-item
    %start-indented-code %try-table))

;;; Continuation: 0 matched, 1 not matched, 2 line consumed

(defun %continue (c)
  (ecase (node-type c)
    (:document 0)
    (:block-quote
     (if (and (not *indented*) (eql (%peek *next-nonspace*) #\>))
         (progn (%advance-next-nonspace)
                (%advance-offset 1 nil)
                (when (space-or-tab-p (%peek)) (%advance-offset 1 t))
                0)
         1))
    (:item
     (cond (*blank*
            (if (null (node-kids c))
                1
                (progn (%advance-next-nonspace) 0)))
           ((>= *indent* (+ (node-marker-offset c) (node-padding c)))
            (%advance-offset (+ (node-marker-offset c) (node-padding c)) t)
            0)
           (t 1)))
    (:footnote
     (cond (*blank* (%advance-next-nonspace) 0)
           ((>= *indent* 4) (%advance-offset 4 t) 0)
           (t 1)))
    (:list 0)
    ((:heading :thematic-break) 1)
    (:code-block
     (if (node-fenced c)
         (let* ((s *line*) (i *next-nonspace*) (ch (node-fence-char c)))
           (if (and (<= *indent* 3) (eql (%char-at s i) ch)
                    (let ((k (%match-run s i ch)))
                      (and (>= k (node-fence-length c)) (%only-ws-after s (+ i k)))))
               (progn (setf *last-line-length* (length s))
                      (%finalize c)
                      2)
               (progn (loop repeat (node-fence-offset c)
                            while (space-or-tab-p (%peek))
                            do (%advance-offset 1 t))
                      0)))
         (cond ((>= *indent* +code-indent+) (%advance-offset +code-indent+ t) 0)
               (*blank* (%advance-next-nonspace) 0)
               (t 1))))
    (:html-block (if (and *blank* (member (node-html-type c) '(6 7))) 1 0))
    (:paragraph (if *blank* 1 0))
    (:table (if *blank* 1 0))))

(defun %accepts-lines-p (type) (member type '(:paragraph :code-block :html-block)))

(defun %incorporate-line (line)
  (let ((container *doc*))
    (setf *oldtip* *tip* *offset* 0 *column* 0 *blank* nil *partial-tab* nil
          *line* line)
    (incf *line-number*)
    (loop for last = (node-last-child container)
          while (and last (node-open last))
          do (setf container last)
             (%find-next-nonspace)
             (case (%continue container)
               (0)
               (1 (setf container (node-parent container)) (return))
               (2 (return-from %incorporate-line nil))))
    (setf *all-closed* (eq container *oldtip*)
          *last-matched* container)
    (let ((matched-leaf (and (not (member (node-type container) '(:paragraph :table)))
                             (%accepts-lines-p (node-type container)))))
      (loop until matched-leaf
            do (%find-next-nonspace)
               (let ((res (and (< (%depth container) *max-nesting*)
                               (loop for start in +block-starts+
                                     for r = (funcall start container)
                                     when (member r '(1 2)) return r))))
                 (case res
                   (1 (setf container *tip*))
                   (2 (setf container *tip* matched-leaf t))
                   (t (%advance-next-nonspace) (return)))))
      ;; the rest of the line is text
      (if (and (not *all-closed*) (not *blank*) (eq (node-type *tip*) :paragraph))
          (%add-line)                   ; lazy continuation
          (progn
            (%close-unmatched-blocks)
            (when (and *blank* (node-last-child container))
              (setf (node-last-line-blank (node-last-child container)) t))
            (let ((type (node-type container)))
              (setf (node-last-line-blank container)
                    (and *blank*
                         (not (or (member type '(:block-quote :heading :thematic-break :footnote))
                                  (and (eq type :code-block) (node-fenced container))
                                  (and (eq type :item) (null (node-kids container))
                                       (eql (node-start-line container) *line-number*))))))
              (loop for p = (node-parent container) then (node-parent p)
                    while p do (setf (node-last-line-blank p) nil))
              (cond ((%accepts-lines-p type)
                     (%add-line)
                     (when (and (eq type :html-block)
                                (<= 1 (node-html-type container) 5)
                                (%html-block-ends-p (node-html-type container) *line* *offset*))
                       (%finalize container)))
                    ((eq type :table)
                     (when (and (< *offset* (length line)) (not *blank*))
                       (push (split-table-row (subseq line *next-nonspace*)) (node-rows container))))
                    ((and (< *offset* (length line)) (not *blank*))
                     (%add-child :paragraph)
                     (%advance-next-nonspace)
                     (%add-line)))))))
    (setf *last-line-length* (length line))))

(defun %split-source (string)
  "STRING → lines: split at LF, CR LF or CR; no empty tail; NUL → U+FFFD."
  (let ((s (substitute (code-char #xFFFD) (code-char 0) string))
        (lines '()) (start 0))
    (let ((n (length s)))
      (loop while (< start n)
            do (let* ((p (or (position-if (lambda (c) (or (char= c #\Newline) (char= c #\Return)))
                                          s :start start)
                             n)))
                 (push (subseq s start p) lines)
                 (setf start (cond ((>= p n) n)
                                   ((and (char= (char s p) #\Return) (< (1+ p) n)
                                         (char= (char s (1+ p)) #\Newline))
                                    (+ p 2))
                                   (t (1+ p)))))))
    (nreverse lines)))

(defun parse-block-tree (string)
  "Phase 1: STRING → the document node (all blocks closed)."
  (let* ((*doc* (%make-node :document nil))
         (*tip* *doc*) (*oldtip* *doc*) (*line-number* 0) (*last-line-length* 0)
         (*line* "") (*offset* 0) (*column* 0) (*next-nonspace* 0)
         (*next-nonspace-column* 0) (*indent* 0) (*indented* nil) (*blank* nil)
         (*partial-tab* nil) (*all-closed* t) (*last-matched* *doc*))
    (dolist (line (%split-source string))
      (%incorporate-line line))
    (let ((last (node-last-child *doc*)))
      (setf *open-fence*
            (and last (node-open last) (eq (node-type last) :code-block) (node-fenced last)
                 (cons (node-fence-char last) (node-fence-length last)))))
    (loop while *tip* do (%finalize *tip*))
    *doc*))
