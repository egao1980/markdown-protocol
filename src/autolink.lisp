(in-package #:markdown-protocol)

;;; GFM autolink extension (cmark-gfm autolink.c): www., http(s)://, ftp:// and
;;; e-mail addresses in text become links. Runs on finished inlines, outside
;;; links, images and code.

(defun %autolink-trim (s start end)
  "END with trailing punctuation, unbalanced ) and a trailing entity dropped."
  (let ((lt (position #\< s :start start :end end))
        (opens nil) (closes nil))
    (when lt (setf end lt))
    (loop while (> end start)
          do (let ((c (char s (1- end))))
               (cond ((find c "?!.,:*_~'\"") (decf end))
                     ((char= c #\;)
                      (let ((k (- end 2)))
                        (loop while (and (> k start) (ascii-letter-p (char s k))) do (decf k))
                        (if (and (< k (- end 2)) (char= (char s k) #\&))
                            (setf end k)
                            (decf end))))
                     ((char= c #\))
                      ;; Count the parens once; only ) is dropped below (#6).
                      (unless opens
                        (setf opens (count #\( s :start start :end end)
                              closes (count #\) s :start start :end end)))
                      (if (<= closes opens)
                          (return)
                          (progn (decf closes) (decf end))))
                     (t (return)))))
    end))

(defvar *domain-run* nil
  "(string from j d1 d2 us-last us-prev) of the last domain run scanned.")

(defun %domain-run (s i)
  "(j d1 d2 us-last us-prev) for the run of domain characters holding S[I]: J
its end, D1 / D2 its last two dots, US-LAST / US-PREV the _ after D1 and
between D2 and D1. Where a run ends does not depend on where it is entered,
so each run is scanned once however many www. candidates it holds (#6)."
  (destructuring-bind (&optional string from . info) *domain-run*
    (if (and (eq string s) (<= from i (first info)))
        (copy-list info)
        (let ((j i) (d1 nil) (d2 nil) (us-last 0) (us-prev 0) (n (length s)))
          (loop while (< j n)
                do (let ((c (char s j)))
                     (cond ((char= c #\_) (incf us-last) (incf j))
                           ((char= c #\.)
                            (if (ascii-alnum-p (%char-at s (1+ j)))
                                (setf d2 d1 d1 j us-prev us-last us-last 0 j (1+ j))
                                (return)))
                           ((or (ascii-alnum-p c) (char= c #\-) (> (char-code c) 127)) (incf j))
                           (t (return)))))
          (let ((info (list j d1 d2 us-last us-prev)))
            (setf *domain-run* (list* s i info))
            (copy-list info))))))

(defun %autolink-domain (s i need-dot)
  "End of a valid domain at S[I], or NIL. The last label and the one before
it hold no _."
  (destructuring-bind (j d1 d2 us-last us-prev) (%domain-run s i)
    (cond ((and d2 (>= d2 i)))
          ((and d1 (>= d1 i))
           (setf us-prev (count #\_ s :start i :end d1)))
          (t (setf d1 nil
                   us-last (count #\_ s :start i :end j)
                   us-prev 0)))
    (and (> j i) (zerop us-last) (zerop us-prev) (or (not need-dot) d1) j)))

(defvar *path-end* nil
  "(string from . end): no whitespace or < in STRING between FROM and END.")

(defun %autolink-path-end (s i)
  (destructuring-bind (&optional string from . end) *path-end*
    (if (and (eq string s) (<= from i end))
        end
        (let ((end (or (position-if (lambda (c) (or (whitespace-char-p c) (char= c #\<))) s :start i)
                       (length s))))
          (setf *path-end* (list* s i end))
          end))))

(defun %boundary-p (s i)
  (or (zerop i) (let ((c (char s (1- i)))) (or (whitespace-char-p c) (find c "*_~(")))))

(defun %autolink-at (s i)
  "→ (values url-text href start end) for a link starting at or around S[I]."
  (cond ((and (%boundary-p s i) (%prefix-ci-p "www." s i))
         (let ((d (%autolink-domain s i t)))
           (when d
             (let ((e (%autolink-trim s i (%autolink-path-end s d))))
               (when (> e i)
                 (values (subseq s i e) (concatenate 'string "http://" (subseq s i e)) i e))))))
        ((and (%boundary-p s i)
              (find-if (lambda (p) (%prefix-ci-p p s i)) '("http://" "https://" "ftp://")))
         (let* ((h (+ i (length (find-if (lambda (p) (%prefix-ci-p p s i))
                                         '("http://" "https://" "ftp://")))))
                (d (%autolink-domain s h nil)))
           (when d
             (let ((e (%autolink-trim s i (%autolink-path-end s d))))
               (when (> e h) (values (subseq s i e) (subseq s i e) i e))))))
        ((and (or (ascii-alnum-p (char s i)) (find (char s i) ".+-_"))
              (or (zerop i) (not (or (ascii-alnum-p (char s (1- i))) (find (char s (1- i)) ".+-_@")))))
         (let* ((at (or (position-if-not (lambda (c) (or (ascii-alnum-p c) (find c ".+-_"))) s :start i)
                        (length s))))
           (when (and (> at i) (eql (%char-at s at) #\@))
             (let ((j (1+ at)) (dots 0) (n (length s)))
               (loop while (< j n)
                     do (let ((c (char s j)))
                          (cond ((ascii-alnum-p c) (incf j))
                                ((and (char= c #\.) (ascii-alnum-p (%char-at s (1+ j)))) (incf dots) (incf j))
                                ((find c "-_") (incf j))
                                (t (return)))))
               (when (and (plusp dots) (> j (1+ at))
                          (let ((last (char s (1- j)))) (or (ascii-letter-p last) (char= last #\.))))
                 (let ((e (%autolink-trim s i j)))
                   (when (> e (1+ at))
                     (values (subseq s i e) (concatenate 'string "mailto:" (subseq s i e)) i e))))))))))

(defun %autolink-string (s)
  (let ((out '()) (start 0) (i 0) (n (length s)) (*path-end* nil) (*domain-run* nil))
    (loop while (< i n)
          do (multiple-value-bind (text href b e) (%autolink-at s i)
               (if text
                   (progn (when (> b start) (push (subseq s start b) out))
                     (push (list :link href (list text)) out)
                     (setf start e i e))
                   (incf i))))
    (when (< start n) (push (subseq s start) out))
    (nreverse out)))

(defun extended-autolinks (inlines)
  (loop for x in inlines
        append (cond ((stringp x) (%autolink-string x))
                     ((member (first x) '(:emph :strong :strike))
                      (list (list (first x) (extended-autolinks (second x)))))
                     (t (list x)))))
