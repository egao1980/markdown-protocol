(in-package #:markdown-protocol/tests)

;;; Spec corpora (tests/corpus):
;;;  - commonmark-0.31.2-spec.json: https://spec.commonmark.org/0.31.2/spec.json
;;;  - gfm-0.29.0.gfm.13-extensions.json: the extension examples of
;;;    https://github.com/github/cmark-gfm/blob/0.29.0.gfm.13/test/spec.txt
;;;    (scripts/gen-gfm-corpus.py)
;;; Each example: parse, render with SPEC-HTML, compare with "html".

(defun %corpus (name)
  (let ((path (asdf:system-relative-pathname "markdown-protocol" (format nil "tests/corpus/~A" name))))
    (with-open-file (in path :external-format :utf-8)
      (let ((s (make-string (file-length in))))
        (coerce (json-protocol:decode (subseq s 0 (read-sequence s in))) 'list)))))

(defparameter *commonmark* (%corpus "commonmark-0.31.2-spec.json"))
(defparameter *gfm* (%corpus "gfm-0.29.0.gfm.13-extensions.json"))

(defun %field (ex key) (gethash key ex))

(defun spec-example-html (markdown &rest options)
  (handler-case (spec-html (apply #'md:parse-markdown markdown options))
    (error (e) (format nil "ERROR: ~A" e))))

(defun spec-sections (corpus)
  "Section names of CORPUS in order."
  (remove-duplicates (mapcar (lambda (ex) (%field ex "section")) corpus)
                     :test #'string= :from-end t))

(defun spec-run (corpus section options)
  "→ (values passed total failed-example-numbers) for SECTION."
  (let ((passed 0) (total 0) (failed '()))
    (dolist (ex corpus)
      (when (string= section (%field ex "section"))
        (incf total)
        (if (string= (%field ex "html")
                     (apply #'spec-example-html (%field ex "markdown") options))
            (incf passed)
            (push (%field ex "example") failed))))
    (values passed total (nreverse failed))))

(defun spec-report (corpus options &optional (stream *standard-output*))
  "Print the pass rate per section. → (values passed total)."
  (let ((p 0) (n 0))
    (dolist (s (spec-sections corpus))
      (multiple-value-bind (passed total failed) (spec-run corpus s options)
        (incf p passed) (incf n total)
        (format stream "~&~4D/~4D  ~A~@[  failed: ~{~D~^ ~}~]~%" passed total s failed)))
    (format stream "~&~4D/~4D  total~%" p n)
    (values p n)))

(defparameter +commonmark-options+ '(:html t :titles t :extensions ()))
(defparameter +gfm-options+ `(:html t :titles t :extensions ,md:+gfm-extensions+))

(deftest-parametrize commonmark-spec
    ((section) :rows (mapcar #'list (spec-sections *commonmark*)))
  (multiple-value-bind (passed total failed) (spec-run *commonmark* section +commonmark-options+)
    (ok (= passed total) (format nil "~A: ~D/~D~@[ failed ~{~D~^ ~}~]" section passed total failed))))

(deftest-parametrize gfm-extensions-spec
    ((section) :rows (mapcar #'list (spec-sections *gfm*)))
  (multiple-value-bind (passed total failed) (spec-run *gfm* section +gfm-options+)
    (ok (= passed total) (format nil "~A: ~D/~D~@[ failed ~{~D~^ ~}~]" section passed total failed))))

;;; Second reference: markdown-it-py on GFM extras
;;; (tests/corpus/markdown-it-gfm.json, scripts/gen-markdown-it-fixture.py),
;;; rendered in its HTML shape. Known differences, where we follow GFM
;;; (cmark-gfm) instead:

(defparameter +markdown-it-differences+
  '((8 "footnote labels fold case like link labels (cmark-gfm); markdown-it matches exactly")
    (27 "bare e-mail addresses autolink (GFM spec); markdown-it gfm-like does not")
    (37 "single ~ strikes (GFM spec example 491); markdown-it needs ~~")
    (38 "~~~ runs never strike (GFM); markdown-it strikes the inner ~~")))

(defparameter *markdown-it*
  (with-open-file (in (asdf:system-relative-pathname "markdown-protocol" "tests/corpus/markdown-it-gfm.json")
                      :external-format :utf-8)
    (let ((s (make-string (file-length in))))
      (coerce (gethash "examples" (json-protocol:decode (subseq s 0 (read-sequence s in)))) 'list))))

(defun markdown-it-agreement ()
  "→ (values agreeing total disagreeing-example-numbers)."
  (let ((*flavour* :markdown-it) (agree 0) (differ '()))
    (dolist (ex *markdown-it*)
      (if (string= (%field ex "html") (apply #'spec-example-html (%field ex "markdown") +gfm-options+))
          (incf agree)
          (push (%field ex "example") differ)))
    (values agree (length *markdown-it*) (nreverse differ))))

(deftest markdown-it-cross-check
  (multiple-value-bind (agree total differ) (markdown-it-agreement)
    (ok (equal differ (mapcar #'first +markdown-it-differences+))
        (format nil "~D of ~D agree with markdown-it-py; differ: ~{~D~^ ~}" agree total differ))))

;;; Writer round trip: PARSE (WRITE-MARKDOWN (PARSE md)) = PARSE md over the
;;; corpora.

(defun roundtrip-failures (corpus options)
  (loop for ex in corpus
        for md = (%field ex "markdown")
        for ast = (apply #'md:parse-markdown md options)
        for back = (handler-case (apply #'md:parse-markdown (md:write-markdown ast) options)
                     (error (e) (list :error (princ-to-string e))))
        unless (equal ast back) collect (%field ex "example")))

(deftest-parametrize writer-round-trip
    ((corpus options) :ids ("commonmark" "commonmark-metadata" "commonmark-defaults" "gfm" "markdown-it")
     ('*commonmark* +commonmark-options+)
     ('*commonmark* (list* :code-metadata t +commonmark-options+))
     ('*commonmark* '())
     ('*gfm* +gfm-options+)
     ('*markdown-it* +gfm-options+))
  (let ((failed (roundtrip-failures (symbol-value corpus) options)))
    (ok (null failed) (format nil "~A ~S round trip~@[ differs: ~{~D~^ ~}~]" corpus options failed))))
