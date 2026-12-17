(in-package #:markdown-protocol)

;;; Characters, entities, escapes and reference labels shared by the block
;;; and inline parsers.

(defvar *html* nil "True: raw HTML blocks and inlines are recognised.")
(defvar *titles* nil "True: link and image titles are kept in the AST.")
(defvar *extensions* '() "Enabled GFM extensions (see +GFM-EXTENSIONS+).")

(defvar *refmap*)                       ; normalized label → (dest . title)
(defvar *footmap*)                      ; normalized label → footnote definition node

(defun ext-p (name) (member name *extensions*))

(declaim (inline space-or-tab-p))
(defun space-or-tab-p (ch) (and ch (or (char= ch #\Space) (char= ch #\Tab))))

(defun whitespace-char-p (ch)
  "CommonMark whitespace: space, tab, LF, VT, FF, CR."
  (and ch (member ch '(#\Space #\Tab #\Newline #\Page #\Return #.(code-char 11)))))

(defun unicode-whitespace-p (ch)
  "Unicode Zs, tab, LF, FF, CR (the flanking rules' whitespace)."
  (and ch
       (or (member ch '(#\Tab #\Newline #\Page #\Return))
           (let ((c (char-code ch)))
             (or (= c 32) (= c #xA0) (= c #x1680) (<= #x2000 c #x200A)
                 (= c #x202F) (= c #x205F) (= c #x3000))))))

(defun ascii-punctuation-p (ch)
  (and ch (find ch "!\"#$%&'()*+,-./:;<=>?@[\\]^_`{|}~")))

(defun unicode-punctuation-p (ch)
  "ASCII punctuation or a Unicode P* / S* character."
  (and ch
       (or (ascii-punctuation-p ch)
           (and (> (char-code ch) 127)
                #+sbcl (member (sb-unicode:general-category ch)
                               '(:pc :pd :ps :pe :pi :pf :po :sm :sc :sk :so))
                #-sbcl nil))))

(defun ascii-alnum-p (ch)
  (and ch (< (char-code ch) 128) (alphanumericp ch)))

(defun ascii-letter-p (ch)
  (and ch (< (char-code ch) 128) (alpha-char-p ch)))

;;; Entities

(defvar *entities*
  (let ((h (make-hash-table :test 'equal :size 2300)))
    (dolist (row +entity-rows+ h)
      (setf (gethash (first row) h) (map 'string #'code-char (rest row))))))

(defun %code-point-string (n)
  (string (code-char (if (or (zerop n) (> n #x10FFFF) (<= #xD800 n #xDFFF)) #xFFFD n))))

(defun match-entity (s i)
  "An entity or numeric reference at S[I] (the &) → (values string end), or NIL."
  (let ((n (length s)))
    (when (and (< (1+ i) n) (char= (char s i) #\&))
      (if (char= (char s (1+ i)) #\#)
          (let* ((hex (and (< (+ i 2) n) (char-equal (char s (+ i 2)) #\x)))
                 (start (+ i (if hex 3 2)))
                 (end (or (position-if-not (lambda (c) (digit-char-p c (if hex 16 10))) s :start start) n)))
            (when (and (< start end) (<= (- end start) (if hex 6 7))
                       (< end n) (char= (char s end) #\;))
              (values (%code-point-string (parse-integer s :start start :end end :radix (if hex 16 10)))
                      (1+ end))))
          (let ((end (or (position-if-not #'ascii-alnum-p s :start (1+ i)) n)))
            (when (and (< end n) (char= (char s end) #\;) (> end (1+ i)))
              (let ((v (gethash (subseq s (1+ i) end) *entities*)))
                (when v (values v (1+ end))))))))))

(defun unescape-string (s)
  "S with backslash escapes and entity references resolved."
  (if (not (or (find #\\ s) (find #\& s)))
      s
      (with-output-to-string (out)
        (let ((i 0) (n (length s)))
          (loop while (< i n)
                do (let ((ch (char s i)))
                     (cond ((and (char= ch #\\) (< (1+ i) n) (ascii-punctuation-p (char s (1+ i))))
                            (write-char (char s (1+ i)) out) (incf i 2))
                           ((char= ch #\&)
                            (multiple-value-bind (v end) (match-entity s i)
                              (if v
                                  (progn (write-string v out) (setf i end))
                                  (progn (write-char ch out) (incf i)))))
                           (t (write-char ch out) (incf i)))))))))

(defun normalize-label (s)
  "A reference label for matching: trimmed, inner whitespace collapsed,
Unicode case folded."
  (let ((collapsed (with-output-to-string (out)
                     (let ((space nil) (started nil))
                       (loop for ch across s
                             do (if (whitespace-char-p ch)
                                    (setf space started)
                                    (progn (when space (write-char #\Space out))
                                           (setf space nil started t)
                                           (write-char ch out))))))))
    #+sbcl (sb-unicode:casefold collapsed)
    #-sbcl (string-upcase (string-downcase collapsed))))

(defun trim-ws (s)
  (string-trim '(#\Space #\Tab #\Newline #\Return #\Page) s))

(defun split-lines (s)
  "S split at LF (no empty tail after a final LF)."
  (let ((lines '()) (start 0) (n (length s)))
    (loop while (< start n)
          do (let ((p (or (position #\Newline s :start start) n)))
               (push (subseq s start p) lines)
               (setf start (1+ p))))
    (nreverse lines)))

(defun %match-run (s i ch)
  "Length of the run of CH at S[I]."
  (- (or (position ch s :start i :test-not #'char=) (length s)) i))

(defun %only-ws-after (s i)
  (loop for j from i below (length s) always (space-or-tab-p (char s j))))

(defun %prefix-ci-p (prefix s i)
  (let ((e (+ i (length prefix))))
    (and (<= e (length s)) (string-equal prefix s :start2 i :end2 e))))

(defun %char-at (s i) (and (< -1 i (length s)) (char s i)))

(defvar *markdown-max-nesting* 100
  "Default of PARSE-MARKDOWN's :MAX-NESTING: the deepest block containers and,
separately, the deepest inline emphasis / links in one block. Deeper block
starts and inline delimiters are left as text, so no parse or walk over the
result runs out of stack.")

(defvar *max-nesting* 100 "The cap for the parse running now.")
