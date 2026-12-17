(in-package #:markdown-protocol)

;;; Inline parser: CommonMark §6 (commonmark.js shape). Inlines are built as
;;; a mutable tree (INL), emphasis is resolved with the delimiter stack, then
;;; the tree becomes the plain-list AST.

(defstruct (inl (:constructor %inl (type &optional text)))
  type text dest title label n checked
  src                                   ; link / image: (start . end) in *subject*
  parent prev next first last)

(defun %append-child (parent child)
  (setf (inl-parent child) parent (inl-next child) nil (inl-prev child) (inl-last parent))
  (if (inl-last parent)
      (setf (inl-next (inl-last parent)) child)
      (setf (inl-first parent) child))
  (setf (inl-last parent) child))

(defun %inl-unlink (n)
  (let ((p (inl-parent n)))
    (if (inl-prev n) (setf (inl-next (inl-prev n)) (inl-next n)) (when p (setf (inl-first p) (inl-next n))))
    (if (inl-next n) (setf (inl-prev (inl-next n)) (inl-prev n)) (when p (setf (inl-last p) (inl-prev n))))
    (setf (inl-parent n) nil (inl-prev n) nil (inl-next n) nil)))

(defun %insert-after (n sibling)
  (%inl-unlink sibling)
  (let ((next (inl-next n)) (p (inl-parent n)))
    (setf (inl-next sibling) next (inl-prev sibling) n (inl-next n) sibling (inl-parent sibling) p)
    (if next (setf (inl-prev next) sibling) (setf (inl-last p) sibling))))

(defstruct (delim (:constructor %delim))
  cc num orig node prev next can-open can-close)

(defstruct (bracket (:constructor %bracket))
  node prev prev-delim index image (active t) bracket-after)

(defvar *subject* "")
(defvar *pos* 0)
(defvar *delims* nil)
(defvar *brackets* nil)
(defvar *block* nil)

(defvar *scan-cache* nil
  "NIL, or (:cache . entries) while one subject is parsed. An entry
(needle string from . found) says NEEDLE does not occur in STRING between FROM
and FOUND (NIL: to the end), so each opener does not rescan to the end (#6).")

(defun %search-from (needle s start)
  "Index of NEEDLE (a character or a string) in S at or after START, or NIL;
remembered in *SCAN-CACHE*."
  (flet ((scan () (if (characterp needle)
                      (position needle s :start start)
                      (search needle s :start2 start))))
    (if (null *scan-cache*)
        (scan)
        (let ((entry (assoc needle (cdr *scan-cache*) :test #'eql)))
          (destructuring-bind (&optional string from . found) (cdr entry)
            (if (and entry (eq string s) (<= from start) (or (null found) (>= found start)))
                found
                (let ((found (scan)))
                  (if entry
                      (setf (cdr entry) (list* s start found))
                      (push (list* needle s start found) (cdr *scan-cache*)))
                  found)))))))

(defun %ipeek (&optional (i *pos*)) (and (< i (length *subject*)) (char *subject* i)))

(defun %text (s) (%append-child *block* (%inl :text s)))

;;; Scanners over S from I → end index or NIL

(defun %skip-ws (s i &optional (one-newline t))
  "I past spaces/tabs and (when ONE-NEWLINE) at most one line ending."
  (let ((n (length s)) (nl nil))
    (loop while (< i n)
          do (let ((c (char s i)))
               (cond ((space-or-tab-p c) (incf i))
                     ((and one-newline (char= c #\Newline) (not nl)) (setf nl t) (incf i))
                     (t (return)))))
    i))

(defun %html-ws-end (s i)
  (loop while (and (< i (length s)) (whitespace-char-p (char s i))) do (incf i))
  i)

(defun %tag-name-end (s i)
  (when (ascii-letter-p (%char-at s i))
    (or (position-if-not (lambda (c) (or (ascii-alnum-p c) (char= c #\-))) s :start i)
        (length s))))

(defun match-open-tag (s i)
  (when (eql (%char-at s i) #\<)
    (let ((j (%tag-name-end s (1+ i))) (n (length s)))
      (when j
        (loop
          (let ((k (%html-ws-end s j)))
            (if (and (> k j)
                     (let ((c (%char-at s k))) (and c (or (ascii-letter-p c) (find c "_:")))))
                ;; attribute
                (let* ((e (or (position-if-not (lambda (c) (or (ascii-alnum-p c) (find c "_.:-"))) s :start k) n))
                       (v (%html-ws-end s e)))
                  (if (eql (%char-at s v) #\=)
                      (let* ((w (%html-ws-end s (1+ v))) (q (%char-at s w)))
                        (cond ((member q '(#\" #\'))
                               (let ((close (%search-from q s (1+ w))))
                                 (unless close (return nil))
                                 (setf j (1+ close))))
                              ((and q (not (find q "\"'=<>`")) (> (char-code q) 32))
                               (setf j (or (position-if (lambda (c) (or (find c "\"'=<>`") (<= (char-code c) 32)))
                                                        s :start w)
                                           n)))
                              (t (return nil))))
                      (setf j e)))
                (progn
                  (setf j k)
                  (when (eql (%char-at s j) #\/) (incf j))
                  (return (and (eql (%char-at s j) #\>) (1+ j)))))))))))

(defun match-closing-tag (s i)
  (when (and (eql (%char-at s i) #\<) (eql (%char-at s (1+ i)) #\/))
    (let ((j (%tag-name-end s (+ i 2))))
      (when j
        (let ((k (%html-ws-end s j)))
          (and (eql (%char-at s k) #\>) (1+ k)))))))

(defun %match-html-inline (s i)
  "End of raw inline HTML at S[I], or NIL."
  (flet ((upto (needle start) (let ((p (%search-from needle s start))) (and p (+ p (length needle))))))
    (cond ((%prefix-ci-p "<!-->" s i) (+ i 5))
          ((%prefix-ci-p "<!--->" s i) (+ i 6))
          ((%prefix-ci-p "<!--" s i) (upto "-->" (+ i 4)))
          ((%prefix-ci-p "<?" s i) (upto "?>" (+ i 2)))
          ((%prefix-ci-p "<![CDATA[" s i) (upto "]]>" (+ i 9)))
          ((and (%prefix-ci-p "<!" s i) (ascii-letter-p (%char-at s (+ i 2))))
           (let ((p (%search-from #\> s i))) (and p (1+ p))))
          (t (or (match-open-tag s i) (match-closing-tag s i))))))

(defun %match-autolink (s i)
  "<scheme:…> at S[I] → (values url end)."
  (when (eql (%char-at s i) #\<)
    (let* ((j (1+ i))
           (e (or (position-if-not (lambda (c) (or (ascii-alnum-p c) (find c "+.-"))) s :start j) (length s))))
      (when (and (ascii-letter-p (%char-at s j)) (<= 2 (- e j) 32) (eql (%char-at s e) #\:))
        (let ((close (position-if (lambda (c) (or (char= c #\<) (char= c #\>) (<= (char-code c) 32)))
                                  s :start (1+ e))))
          (when (and close (char= (char s close) #\>))
            (values (subseq s j close) (1+ close))))))))

(defun %email-local-char-p (c) (or (ascii-alnum-p c) (find c ".!#$%&'*+/=?^_`{|}~-")))

(defun %match-domain (s i)
  "End of a domain (labels of [A-Za-z0-9-], 1–63, not starting/ending with -)."
  (let ((j i) (end nil))
    (loop
      (let ((e (or (position-if-not (lambda (c) (or (ascii-alnum-p c) (char= c #\-))) s :start j) (length s))))
        (unless (and (< j e) (<= (- e j) 63) (ascii-alnum-p (char s j)) (ascii-alnum-p (char s (1- e))))
          (return end))
        (setf end e)
        (if (and (eql (%char-at s e) #\.) (ascii-alnum-p (%char-at s (1+ e))))
            (setf j (1+ e))
            (return end))))))

(defun %match-email-autolink (s i)
  (when (eql (%char-at s i) #\<)
    (let ((at (or (position-if-not #'%email-local-char-p s :start (1+ i)) (length s))))
      (when (and (> at (1+ i)) (eql (%char-at s at) #\@))
        (let ((e (%match-domain s (1+ at))))
          (when (and e (eql (%char-at s e) #\>))
            (values (subseq s (1+ i) e) (1+ e))))))))

;;; Links: destination, title, label

(defun %parse-destination (s i)
  "→ (values destination end) or NIL."
  (let ((n (length s)))
    (if (eql (%char-at s i) #\<)
        (let ((j (1+ i)))
          (loop while (< j n)
                do (let ((c (char s j)))
                     (cond ((char= c #\>) (return-from %parse-destination
                                            (values (unescape-string (subseq s (1+ i) j)) (1+ j))))
                           ((or (char= c #\<) (char= c #\Newline)) (return-from %parse-destination nil))
                           ((and (char= c #\\) (< (1+ j) n) (ascii-punctuation-p (char s (1+ j)))) (incf j 2))
                           (t (incf j)))))
          nil)
        (let ((j i) (parens 0))
          (loop while (< j n)
                do (let ((c (char s j)))
                     (cond ((and (char= c #\\) (< (1+ j) n) (ascii-punctuation-p (char s (1+ j)))) (incf j 2))
                           ((char= c #\()
                            ;; At most 32 nested parens, as cmark and markdown-it: an unclosed run
                            ;; stops here instead of scanning to the end for every link (#6).
                            (when (> (incf parens) 32) (return-from %parse-destination nil))
                            (incf j))
                           ((char= c #\)) (if (< parens 1) (return) (progn (decf parens) (incf j))))
                           ((or (whitespace-char-p c) (< (char-code c) 32) (= (char-code c) 127)) (return))
                           (t (incf j)))))
          (when (and (= j i) (not (eql (%char-at s j) #\)))) (return-from %parse-destination nil))
          (when (/= parens 0) (return-from %parse-destination nil))
          (values (unescape-string (subseq s i j)) j)))))

(defun %parse-title (s i)
  "→ (values title end) or NIL."
  (let* ((open (%char-at s i))
         (close (case open (#\" #\") (#\' #\') (#\( #\)))))
    (when close
      (let ((j (1+ i)) (n (length s)))
        (loop while (< j n)
              do (let ((c (char s j)))
                   (cond ((char= c close) (return-from %parse-title
                                            (values (unescape-string (subseq s (1+ i) j)) (1+ j))))
                         ((and (char= open #\() (char= c #\()) (return-from %parse-title nil))
                         ((and (char= c #\\) (< (1+ j) n)) (incf j 2))
                         (t (incf j)))))
        nil))))

(defun %parse-label (s i)
  "Length of a link label [..] at S[I] (≤ 999 chars inside), else 0."
  (if (not (eql (%char-at s i) #\[))
      0
      (let ((j (1+ i)) (n (length s)))
        (loop while (and (< j n) (<= (- j i) 1000))
              do (let ((c (char s j)))
                   (cond ((char= c #\]) (return-from %parse-label (1+ (- j i))))
                         ((char= c #\[) (return-from %parse-label 0))
                         ((and (char= c #\\) (< (1+ j) n)) (incf j 2))
                         (t (incf j)))))
        0)))

(defun %line-end-after-spaces (s i)
  "End index when S[I..] is spaces/tabs then a newline or the end, else NIL."
  (let ((j i) (n (length s)))
    (loop while (and (< j n) (space-or-tab-p (char s j))) do (incf j))
    (cond ((>= j n) j)
          ((char= (char s j) #\Newline) (1+ j)))))

(defun parse-reference (s &optional (start 0))
  "A link reference definition at START of S: record it in *REFMAP* (first
wins) → the characters consumed, or 0. START lets a caller walk a run of
definitions without copying S (#6)."
  (let* ((n (%parse-label s start))
         (k (+ start n)))
    (when (or (zerop n) (not (eql (%char-at s k) #\:))) (return-from parse-reference 0))
    (let ((raw (subseq s (1+ start) (1- k))))
      (when (and (ext-p :footnote) (plusp (length raw)) (char= (char raw 0) #\^))
        (return-from parse-reference 0))
      (multiple-value-bind (dest j) (%parse-destination s (%skip-ws s (1+ k)))
        (unless dest (return-from parse-reference 0))
        (let* ((before-title j)
               (tstart (%skip-ws s j))
               (title nil) (end nil))
          (when (> tstart before-title)
            (multiple-value-bind (tt te) (%parse-title s tstart)
              (when tt
                (let ((e (%line-end-after-spaces s te)))
                  (when e (setf title tt end e))))))
          (unless end
            (setf end (%line-end-after-spaces s before-title)))
          (unless end (return-from parse-reference 0))
          (let ((norm (normalize-label raw)))
            (when (zerop (length norm)) (return-from parse-reference 0))
            (unless (nth-value 1 (gethash norm *refmap*))
              (setf (gethash norm *refmap*) (cons dest title)))
            (- end start)))))))

;;; Delimiters

(defun %scan-delims (cc)
  (let* ((start *pos*)
         (num (%match-run *subject* start cc))
         (before (if (zerop start) #\Newline (char *subject* (1- start))))
         (after (or (%ipeek (+ start num)) #\Newline))
         (after-ws (unicode-whitespace-p after))
         (after-p (unicode-punctuation-p after))
         (before-ws (unicode-whitespace-p before))
         (before-p (unicode-punctuation-p before))
         (left (and (not after-ws) (or (not after-p) before-ws before-p)))
         (right (and (not before-ws) (or (not before-p) after-ws after-p))))
    (if (char= cc #\_)
        (values num (and left (or (not right) before-p)) (and right (or (not left) after-p)))
        (values num left right))))

(defun %handle-delim (cc)
  (multiple-value-bind (num can-open can-close) (%scan-delims cc)
    (let ((node (%inl :text (subseq *subject* *pos* (+ *pos* num)))))
      (incf *pos* num)
      (%append-child *block* node)
      (when (and (char= cc #\~) (> num 2))
        (setf can-open nil can-close nil))
      (when (or can-open can-close)
        (let ((d (%delim :cc cc :num num :orig num :node node :prev *delims*
                         :can-open can-open :can-close can-close)))
          (when *delims* (setf (delim-next *delims*) d))
          (setf *delims* d))))))

(defun %remove-delim (d)
  (when (delim-prev d) (setf (delim-next (delim-prev d)) (delim-next d)))
  (if (delim-next d)
      (setf (delim-prev (delim-next d)) (delim-prev d))
      (setf *delims* (delim-prev d))))

(defun %process-emphasis (bottom)
  (let ((openers-bottom (make-hash-table :test 'equal))
        (closer *delims*))
    (loop while (and closer (not (eq (delim-prev closer) bottom)))
          do (setf closer (delim-prev closer)))
    (loop while closer
          do (if (not (delim-can-close closer))
                 (setf closer (delim-next closer))
                 (let* ((cc (delim-cc closer))
                        (key (list cc (if (delim-can-open closer) 1 0) (mod (delim-orig closer) 3)
                                   (if (char= cc #\~) (delim-orig closer) 0)))
                        (limit (gethash key openers-bottom))
                        (opener (delim-prev closer))
                        (found nil)
                        (old-closer closer))
                   (loop while (and opener (not (eq opener bottom)) (not (eq opener limit)))
                         do (when (and (char= (delim-cc opener) cc) (delim-can-open opener)
                                       (if (char= cc #\~)
                                           (= (delim-num opener) (delim-num closer))
                                           (not (and (or (delim-can-open closer) (delim-can-close opener))
                                                     (/= 0 (mod (delim-orig closer) 3))
                                                     (= 0 (mod (+ (delim-orig opener) (delim-orig closer)) 3))))))
                              (setf found t) (return))
                            (setf opener (delim-prev opener)))
                   (if (not found)
                       (setf closer (delim-next closer))
                       (let* ((use (cond ((char= cc #\~) (delim-num closer))
                                         ((and (>= (delim-num closer) 2) (>= (delim-num opener) 2)) 2)
                                         (t 1)))
                              (o (delim-node opener)) (c (delim-node closer))
                              (wrap (%inl (cond ((char= cc #\~) :strike) ((= use 1) :emph) (t :strong))
                                          ;; its delimiters, for %FLATTEN-INL
                                          (make-string use :initial-element cc))))
                         (decf (delim-num opener) use) (decf (delim-num closer) use)
                         (setf (inl-text o) (subseq (inl-text o) 0 (- (length (inl-text o)) use))
                               (inl-text c) (subseq (inl-text c) 0 (- (length (inl-text c)) use)))
                         (loop for tmp = (inl-next o) then next
                               for next = (and tmp (inl-next tmp))
                               while (and tmp (not (eq tmp c)))
                               do (%inl-unlink tmp) (%append-child wrap tmp))
                         (%insert-after o wrap)
                         ;; drop delimiters between opener and closer
                         (setf (delim-next opener) closer (delim-prev closer) opener)
                         (when (zerop (delim-num opener)) (%inl-unlink o) (%remove-delim opener))
                         (when (zerop (delim-num closer))
                           (%inl-unlink c)
                           (let ((next (delim-next closer)))
                             (%remove-delim closer)
                             (setf closer next)))))
                   (unless found
                     (setf (gethash key openers-bottom) (delim-prev old-closer))
                     (unless (delim-can-open old-closer) (%remove-delim old-closer))))))
    (loop while (and *delims* (not (eq *delims* bottom))) do (%remove-delim *delims*))))

;;; Brackets and links

(defun %add-bracket (node index image)
  (when *brackets* (setf (bracket-bracket-after *brackets*) t))
  (setf *brackets* (%bracket :node node :prev *brackets* :prev-delim *delims*
                             :index index :image image)))

(defun %remove-bracket () (setf *brackets* (bracket-prev *brackets*)))

(defun %spnl (i) (%skip-ws *subject* i))

(defun %handle-close-bracket ()
  (incf *pos*)
  (let ((start *pos*) (opener *brackets*))
    (cond ((null opener) (%text "]") (return-from %handle-close-bracket))
          ((not (bracket-active opener)) (%text "]") (%remove-bracket) (return-from %handle-close-bracket)))
    (let ((image (bracket-image opener)) dest title matched footnote)
      ;; inline link
      (when (eql (%ipeek) #\()
        (block inline
          (let ((i (%spnl (1+ *pos*))))
            (multiple-value-bind (d j) (%parse-destination *subject* i)
              (unless d (return-from inline))
              (let ((k (%spnl j)))
                (when (and (> k j) (whitespace-char-p (char *subject* (1- k))))
                  (multiple-value-bind (tt te) (%parse-title *subject* k)
                    (when tt (setf title tt k (%spnl te)))))
                (when (eql (%ipeek k) #\))
                  (setf dest d matched t *pos* (1+ k))))))))
      (unless matched
        (setf title nil)
        (let* ((before *pos*)
               (n (%parse-label *subject* before))
               (inner-length (- (1- start) (bracket-index opener)))
               ;; A label holds at most 999 characters: longer bracket text is
               ;; never one, so it is not copied at every ] (#6).
               (inner (and (<= inner-length 999)
                           (subseq *subject* (bracket-index opener) (1- start))))
               (label (cond ((> n 2) (subseq *subject* (1+ before) (+ before n -1)))
                            ((not (bracket-bracket-after opener)) inner))))
          (when (and inner (ext-p :footnote) (not image) (= n 0)
                     (> (length inner) 1) (char= (char inner 0) #\^)
                     (gethash (normalize-label (subseq inner 1)) *footmap*))
            (setf footnote (subseq inner 1) matched t))
          (if (> n 0) (setf *pos* (+ before n)) (setf *pos* start))
          (when (and label (not footnote))
            (multiple-value-bind (ref found) (gethash (normalize-label label) *refmap*)
              (if found
                  (setf dest (car ref) title (cdr ref) matched t)
                  (setf *pos* start))))))
      (cond (matched
             (let ((node (%inl (cond (footnote :footnote-ref) (image :image) (t :link)))))
               (setf (inl-dest node) dest
                     (inl-title node) (and title (plusp (length title)) title)
                     (inl-label node) footnote
                     (inl-src node) (cons (- (bracket-index opener) (if image 2 1)) *pos*))
               (unless footnote
                 (loop for tmp = (inl-next (bracket-node opener)) then next
                       for next = (and tmp (inl-next tmp))
                       while tmp
                       do (%inl-unlink tmp) (%append-child node tmp)))
               (when footnote
                 (loop for tmp = (inl-next (bracket-node opener)) then next
                       for next = (and tmp (inl-next tmp))
                       while tmp do (%inl-unlink tmp)))
               (%append-child *block* node)
               (%process-emphasis (bracket-prev-delim opener))
               (%remove-bracket)
               (%inl-unlink (bracket-node opener))
               (unless image
                 (loop for b = *brackets* then (bracket-prev b)
                       while b do (unless (bracket-image b) (setf (bracket-active b) nil))))))
            (t (%remove-bracket)
               (setf *pos* start)
               (%text "]"))))))

;;; The main loop

(defun %special-char-p (c)
  (or (find c (load-time-value (coerce '(#\Newline #\` #\[ #\] #\\ #\! #\< #\& #\* #\_) 'string)))
      (and (char= c #\~) (ext-p :strikethrough))))

(defun %parse-newline ()
  (incf *pos*)
  (let ((last (inl-last *block*)))
    (if (and last (eq (inl-type last) :text)
             (plusp (length (inl-text last)))
             (char= (char (inl-text last) (1- (length (inl-text last)))) #\Space))
        (let* ((s (inl-text last))
               (hard (and (> (length s) 1) (char= (char s (- (length s) 2)) #\Space))))
          (setf (inl-text last) (string-right-trim " " s))
          (%append-child *block* (%inl (if hard :hard-break :soft-break))))
        (%append-child *block* (%inl :soft-break))))
  (loop while (eql (%ipeek) #\Space) do (incf *pos*)))

(defvar *backtick-runs* nil
  "NIL until the subject's first code span opener; then a hash table: run
length → ascending start positions of the subject's backtick runs (#6).")

(defun %scan-backtick-runs (s)
  (let ((table (make-hash-table)) (i 0))
    (loop for p = (position #\` s :start i)
          while p
          do (let ((run (%match-run s p #\`)))
               (push p (gethash run table))
               (setf i (+ p run))))
    (maphash (lambda (k v) (setf (gethash k table) (nreverse v))) table)
    table))

(defun %parse-backticks ()
  (let* ((s *subject*) (start *pos*) (k (%match-run s start #\`)) (after (+ start k))
         (table (or *backtick-runs* (setf *backtick-runs* (%scan-backtick-runs s))))
         ;; The first run of exactly K backticks after the opener closes it.
         (p (loop for q = (first (gethash k table))
                  while (and q (< q after))
                  do (pop (gethash k table))
                  finally (return q))))
    (if (null p)
        (progn (setf *pos* after) (%text (subseq s start after)))
        (let ((c (substitute #\Space #\Newline (subseq s after p))))
          (when (and (> (length c) 1) (char= (char c 0) #\Space) (char= (char c (1- (length c))) #\Space)
                     (find #\Space c :test-not #'char=))
            (setf c (subseq c 1 (1- (length c)))))
          (%append-child *block* (%inl :code c))
          (setf *pos* (+ p k))))))

(defun %parse-inline ()
  (let ((c (%ipeek)))
    (case c
      (#\Newline (%parse-newline))
      (#\\ (let ((nx (%ipeek (1+ *pos*))))
             (cond ((eql nx #\Newline) (incf *pos* 2)
                    (%append-child *block* (%inl :hard-break))
                    (loop while (eql (%ipeek) #\Space) do (incf *pos*)))
                   ((ascii-punctuation-p nx) (incf *pos* 2) (%text (string nx)))
                   (t (incf *pos*) (%text "\\")))))
      (#\` (%parse-backticks))
      ((#\* #\_) (%handle-delim c))
      (#\[ (let ((n (%inl :text "[")))
             (%append-child *block* n)
             (incf *pos*)
             (%add-bracket n *pos* nil)))
      (#\! (if (eql (%ipeek (1+ *pos*)) #\[)
               (let ((n (%inl :text "![")))
                 (%append-child *block* n)
                 (incf *pos* 2)
                 (%add-bracket n *pos* t))
               (progn (incf *pos*) (%text "!"))))
      (#\] (%handle-close-bracket))
      (#\< (multiple-value-bind (url end) (%match-autolink *subject* *pos*)
             (if url
                 (let ((l (%inl :link)))
                   (setf (inl-dest l) url)
                   (%append-child l (%inl :text url))
                   (%append-child *block* l)
                   (setf *pos* end))
                 (multiple-value-bind (email end) (%match-email-autolink *subject* *pos*)
                   (if email
                       (let ((l (%inl :link)))
                         (setf (inl-dest l) (concatenate 'string "mailto:" email))
                         (%append-child l (%inl :text email))
                         (%append-child *block* l)
                         (setf *pos* end))
                       (let ((end (and *html* (%match-html-inline *subject* *pos*))))
                         (if end
                             (progn (%append-child *block* (%inl :html (subseq *subject* *pos* end)))
                                    (setf *pos* end))
                             (progn (incf *pos*) (%text "<")))))))))
      (#\& (multiple-value-bind (v end) (match-entity *subject* *pos*)
             (if v
                 (progn (%text v) (setf *pos* end))
                 (progn (incf *pos*) (%text "&")))))
      (t (if (and (eql c #\~) (ext-p :strikethrough))
             (%handle-delim c)
             (let ((end (or (position-if #'%special-char-p *subject* :start (1+ *pos*))
                            (length *subject*))))
               (%text (subseq *subject* *pos* end))
               (setf *pos* end)))))))

(defun %flatten-inl (c)
  "Replace container C by its source: a link or image by the text it was
parsed from, emphasis by its delimiters around its children. → the first
node put in C's place."
  (if (member (inl-type c) '(:link :image))
      (let ((tx (%inl :text (subseq *subject* (car (inl-src c)) (cdr (inl-src c))))))
        (%insert-after c tx)
        (%inl-unlink c)
        tx)
      (let ((open (%inl :text (inl-text c)))
            (close (%inl :text (inl-text c))))
        (%insert-after c open)
        (let ((last open))
          (loop for k = (inl-first c) then next
                for next = (and k (inl-next k))
                while k
                do (%insert-after last k)
                   (setf last k))
          (%insert-after last close))
        (%inl-unlink c)
        open)))

(defun %cap-nesting (root max)
  "Containers (emphasis, links, images) nested deeper than MAX under ROOT are
flattened to their source text, without recursion (#7)."
  (let ((stack (list (cons root 0))))
    (loop while stack
          do (destructuring-bind (n . d) (pop stack)
               (let ((c (inl-first n)))
                 (loop while c
                       do (cond ((not (member (inl-type c) '(:emph :strong :strike :link :image)))
                                 (setf c (inl-next c)))
                                ((< d max)
                                 (push (cons c (1+ d)) stack)
                                 (setf c (inl-next c)))
                                (t (setf c (%flatten-inl c))))))))))

(defun parse-inlines (string)
  "STRING (block text) → an INL :root node holding its inlines, nested at most
*MAX-NESTING* deep."
  (let ((*subject* (trim-ws string))
        (*pos* 0) (*delims* nil) (*brackets* nil)
        (*scan-cache* (list :cache)) (*backtick-runs* nil)
        (*block* (%inl :root)))
    (loop while (< *pos* (length *subject*)) do (%parse-inline))
    (%process-emphasis nil)
    (%cap-nesting *block* *max-nesting*)
    *block*))

;;; INL tree → AST

(defvar *footnote-order*)               ; (labels-vector . label→number table), first-reference order               ; labels in first-reference order

(defun %footnote-number (label)
  (let ((key (normalize-label label)))
    (destructuring-bind (order . numbers) *footnote-order*
      (or (gethash key numbers)
          (progn (vector-push-extend key order)
            (setf (gethash key numbers) (fill-pointer order)))))))

(defun %merge-text (items)
  "ITEMS with adjacent strings merged and empty strings dropped."
  (let ((out '()) (run '()))
    (flet ((flush ()
             (when run
               (push (if (rest run)
                         (with-output-to-string (o) (dolist (r (nreverse run)) (write-string r o)))
                         (first run))
                     out)
               (setf run '()))))
      (dolist (x items)
        (cond ((stringp x) (when (plusp (length x)) (push x run)))
              (t (flush) (push x out))))
      (flush)
      (nreverse out))))

(defun %inl-children (n)
  (%merge-text (loop for c = (inl-first n) then (inl-next c)
                     while c collect (%inl->ast c))))

(defun %inl->ast (n)
  (ecase (inl-type n)
    (:text (inl-text n))
    ((:emph :strong :strike) (list (inl-type n) (%inl-children n)))
    (:code (list :code (inl-text n)))
    (:html (list :html (inl-text n)))
    (:soft-break '(:soft-break))
    (:hard-break '(:hard-break))
    (:footnote-ref (list :footnote-ref (inl-label n) (%footnote-number (inl-label n))))
    ((:link :image)
     (let ((title (and *titles* (inl-title n))))
       (list* (inl-type n) (inl-dest n) (%inl-children n) (and title (list title)))))))

(defun inline-ast (string)
  "STRING → AST inlines."
  (let ((items (%inl-children (parse-inlines string))))
    (if (ext-p :autolink) (extended-autolinks items) items)))
