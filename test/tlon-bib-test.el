;;; tlon-bib-test.el --- Tests for tlon-bib -*- lexical-binding: t -*-

;;; Commentary:

;; Tests for bibliography functions: abstract cleanup, name formatting,
;; date parsing, BibTeX key generation, and brace removal.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'tlon-bib)
(require 'tlon-md)
(require 'doi-utils)

;;;; tlon-abstract-cleanup

(ert-deftest tlon-abstract-cleanup-removes-xml-tags ()
  "Strip XML tags from abstract text."
  (should (equal "Hello world."
                 (tlon-abstract-cleanup "<p>Hello world</p>"))))

(ert-deftest tlon-abstract-cleanup-removes-latex-tags ()
  "Strip LaTeX-style tags."
  (should (equal "Hello."
                 (tlon-abstract-cleanup "{\\textless}.p{\\textgreater}Hello"))))

(ert-deftest tlon-abstract-cleanup-removes-leading-words ()
  "Strip 'abstract' or 'summary' prefix including trailing space."
  (should (equal "This is the text."
                 (tlon-abstract-cleanup "abstract This is the text.")))
  (should (equal "This is the text."
                 (tlon-abstract-cleanup "summary This is the text."))))

(ert-deftest tlon-abstract-cleanup-adds-trailing-period ()
  "Add a period at the end if missing."
  (should (equal "No period at end."
                 (tlon-abstract-cleanup "No period at end"))))

(ert-deftest tlon-abstract-cleanup-keeps-existing-period ()
  "Do not double a trailing period."
  (should (equal "Already has period."
                 (tlon-abstract-cleanup "Already has period."))))

;;;; tlon-bib-remove-braces

(ert-deftest tlon-bib-remove-braces-basic ()
  "Remove curly braces from a string."
  (should (equal "Hello World" (tlon-bib-remove-braces "{Hello} {World}"))))

(ert-deftest tlon-bib-remove-braces-nested ()
  "Remove nested braces."
  (should (equal "AB" (tlon-bib-remove-braces "{{A}{B}}"))))

(ert-deftest tlon-bib-remove-braces-nil ()
  "Return nil for nil input."
  (should (null (tlon-bib-remove-braces nil))))

(ert-deftest tlon-bib-remove-braces-no-braces ()
  "Return unchanged string when no braces present."
  (should (equal "plain" (tlon-bib-remove-braces "plain"))))

;;;; tlon-bib--join-names

(ert-deftest tlon-bib-join-names-two ()
  "Join two author names with 'and'."
  (should (equal "Alice and Bob"
                 (tlon-bib--join-names '("Alice" "Bob")))))

(ert-deftest tlon-bib-join-names-single ()
  "Single name returns as-is."
  (should (equal "Alice"
                 (tlon-bib--join-names '("Alice")))))

(ert-deftest tlon-bib-join-names-three ()
  "Join three names."
  (should (equal "Alice and Bob and Carol"
                 (tlon-bib--join-names '("Alice" "Bob" "Carol")))))

(ert-deftest tlon-bib-join-names-nil ()
  "Return nil for nil input."
  (should (null (tlon-bib--join-names nil))))

(ert-deftest tlon-bib-join-names-empty-strings ()
  "Return nil when all names are empty strings."
  (should (null (tlon-bib--join-names '("" "  ")))))

(ert-deftest tlon-bib-join-names-trims-whitespace ()
  "Trim whitespace from names."
  (should (equal "Alice and Bob"
                 (tlon-bib--join-names '("  Alice  " " Bob ")))))

;;;; tlon-bib--reverse-name

(ert-deftest tlon-bib-reverse-name-two-parts ()
  "Reverse 'First Last' to 'Last, First'."
  (should (equal "Doe, John" (tlon-bib--reverse-name "John Doe"))))

(ert-deftest tlon-bib-reverse-name-three-parts ()
  "Move only the last token to front."
  (should (equal "Smith, John Michael"
                 (tlon-bib--reverse-name "John Michael Smith"))))

(ert-deftest tlon-bib-reverse-name-already-reversed ()
  "Leave alone if already contains a comma."
  (should (equal "Doe, John" (tlon-bib--reverse-name "Doe, John"))))

(ert-deftest tlon-bib-reverse-name-single-token ()
  "Single-token name returned as-is."
  (should (equal "Aristotle" (tlon-bib--reverse-name "Aristotle"))))

(ert-deftest tlon-bib-reverse-name-empty ()
  "Empty string returned as-is."
  (should (equal "" (tlon-bib--reverse-name ""))))

(ert-deftest tlon-bib-reverse-name-nil ()
  "Nil input returns empty string."
  (should (equal "" (tlon-bib--reverse-name nil))))

;;;; tlon-bib--date-year

(ert-deftest tlon-bib-date-year-iso ()
  "Extract year from ISO date."
  (should (equal "2024" (tlon-bib--date-year "2024-03-15"))))

(ert-deftest tlon-bib-date-year-datetime ()
  "Extract year from datetime string."
  (should (equal "2023" (tlon-bib--date-year "2023-12-01T10:30:00"))))

(ert-deftest tlon-bib-date-year-only ()
  "Extract year from year-only string."
  (should (equal "2020" (tlon-bib--date-year "2020"))))

(ert-deftest tlon-bib-date-year-nil ()
  "Return nil for nil input."
  (should (null (tlon-bib--date-year nil))))

(ert-deftest tlon-bib-date-year-invalid ()
  "Return nil for non-date string."
  (should (null (tlon-bib--date-year "not a date"))))

;;;; tlon-bib--date-iso

(ert-deftest tlon-bib-date-iso-full ()
  "Normalize full ISO date."
  (should (equal "2024-03-15" (tlon-bib--date-iso "2024-03-15"))))

(ert-deftest tlon-bib-date-iso-strips-time ()
  "Strip time component from datetime."
  (should (equal "2024-03-15" (tlon-bib--date-iso "2024-03-15T10:30:00"))))

(ert-deftest tlon-bib-date-iso-year-only ()
  "Pad year-only to January 1st."
  (should (equal "2024-01-01" (tlon-bib--date-iso "2024"))))

(ert-deftest tlon-bib-date-iso-nil ()
  "Return nil for nil input."
  (should (null (tlon-bib--date-iso nil))))

(ert-deftest tlon-bib-date-iso-invalid ()
  "Return nil for invalid input."
  (should (null (tlon-bib--date-iso "not a date"))))

;;;; tlon-get-abstract-translation

(ert-deftest tlon-get-abstract-translation-found ()
  "Return translation when present."
  (let ((translations '(("key1" . "Translated abstract"))))
    (should (equal "Translated abstract"
                   (tlon-get-abstract-translation "key1" "es" translations)))))

(ert-deftest tlon-get-abstract-translation-not-found ()
  "Return nil when key not in translations."
  (let ((translations '(("key1" . "text"))))
    (should (null (tlon-get-abstract-translation "key2" "es" translations)))))

;;;; tlon-autokey-get-year

(ert-deftest tlon-autokey-get-year-four-digit ()
  "Extract last N digits from year."
  (let ((bibtex-autokey-year-length 4))
    (should (equal "2024" (tlon-autokey-get-year "2024")))))

(ert-deftest tlon-autokey-get-year-two-digit ()
  "Extract last 2 digits."
  (let ((bibtex-autokey-year-length 2))
    (should (equal "24" (tlon-autokey-get-year "2024")))))

(ert-deftest tlon-autokey-get-year-empty ()
  "Return empty string for empty year."
  (let ((bibtex-autokey-year-length 4))
    (should (equal "" (tlon-autokey-get-year "")))))

;;;; tlon-autokey-get-names

(ert-deftest tlon-autokey-get-names-single ()
  "Format a single author name."
  (let ((result (tlon-autokey-get-names "John Doe")))
    (should (stringp result))
    (should (> (length result) 0))))

(ert-deftest tlon-autokey-get-names-empty ()
  "Return empty string for empty input."
  (should (equal "" (tlon-autokey-get-names ""))))

(ert-deftest tlon-autokey-get-names-multiple ()
  "Format multiple authors separated by 'and'."
  (let ((result (tlon-autokey-get-names "John Doe and Jane Smith")))
    (should (stringp result))
    (should (> (length result) 0))))

;;;; tlon-autokey-get-title

(ert-deftest tlon-autokey-get-title-basic ()
  "Format a simple title."
  (let ((result (tlon-autokey-get-title "The Meaning of Life")))
    (should (stringp result))))

(ert-deftest tlon-autokey-get-title-empty ()
  "Return empty string for empty title."
  (should (equal "" (tlon-autokey-get-title ""))))

;;;; tlon-generate-autokey

(ert-deftest tlon-generate-autokey-basic ()
  "Generate a BibTeX key from author, year, title."
  (let ((key (tlon-generate-autokey "John Doe" "2024" "The Meaning of Life")))
    (should (stringp key))
    (should (> (length key) 0))
    ;; bibtex-autokey-year-length defaults to 2, so "2024" -> "24"
    (should (string-match-p "24" key))))

(ert-deftest tlon-generate-autokey-empty-author ()
  "Generate a key with empty author."
  (let ((key (tlon-generate-autokey "" "2024" "Title")))
    (should (stringp key))
    (should (string-match-p "24" key))))

(ert-deftest tlon-generate-autokey-empty-all ()
  "Generate an empty key when all fields are empty."
  (let ((key (tlon-generate-autokey "" "" "")))
    (should (stringp key))))

;;;; tlon-bib-get-citations

(defun tlon-bib-test-stub-uqbar-tools (stdout stderr exit-code &optional calls)
  "Return a `call-process' stub writing STDOUT and STDERR, exiting EXIT-CODE.
The stub honors the (BUFFER STDERR-FILE) destination form the production code
uses. If CALLS is a cons cell, push each call's arguments onto its car."
  (lambda (_program _infile destination _display &rest args)
    (when calls (push args (car calls)))
    (with-current-buffer (car destination)
      (insert stdout))
    (with-temp-file (cadr destination)
      (insert stderr))
    exit-code))

(defconst tlon-bib-test-citations-json
  "{\"Smith2023\": {\"translation_id\": \"Smith2023Es\", \"long\": \"Smith (2023) [T](u)\",
 \"short\": \"[T](u)\", \"long-audio\": \"Smith, ‘T’\", \"short-audio\": \"‘T’\"}}"
  "What `uqbar-tools citations' prints for one key.")

(ert-deftest tlon-bib-get-citations-parses-output ()
  "The citations come back by key and style; the language and keys are passed on."
  (let* ((calls (list nil))
	 (tlon-bib-uqbar-tools (executable-find "true")))
    (cl-letf (((symbol-function 'call-process)
	       (tlon-bib-test-stub-uqbar-tools tlon-bib-test-citations-json "" 0 calls)))
      (let ((citations (tlon-bib-get-citations '("Smith2023") "es")))
	(should (equal (gethash "long-audio" (gethash "Smith2023" citations)) "Smith, ‘T’"))
	(should (equal (car (car calls)) '("citations" "--lang" "es" "Smith2023")))))))

(ert-deftest tlon-bib-get-citations-reports-failure ()
  "A failing run surfaces its stderr in a `user-error'."
  (let ((tlon-bib-uqbar-tools (executable-find "true")))
    (cl-letf (((symbol-function 'call-process)
	       (tlon-bib-test-stub-uqbar-tools "" "Not in db.bib, stable.bib or fluid.bib: Nope2020\n" 1)))
      (let ((err (should-error (tlon-bib-get-citations '("Nope2020") "es") :type 'user-error)))
	(should (string-match-p "Nope2020" (cadr err)))))))

(ert-deftest tlon-bib-do-replace-keys-with-citations-audio ()
  "Each `Cite' tag becomes its long or short audio citation, in one call."
  (let ((calls (list nil))
	(tlon-bib-uqbar-tools (executable-find "true")))
    (cl-letf (((symbol-function 'call-process)
	       (tlon-bib-test-stub-uqbar-tools tlon-bib-test-citations-json "" 0 calls)))
      (with-temp-buffer
	(insert "A <Cite bibKey=\"Smith2023\" />. B <Cite bibKey=\"Smith2023\" short />.")
	(tlon-bib-do-replace-keys-with-citations 'audio "es")
	(should (equal (buffer-string) "A Smith, ‘T’. B ‘T’."))
	(should (= (length (car calls)) 1))))))

;;;; Background abstract lookup

(defconst tlon-bib-test--fake-curl
  "#!/bin/sh
for arg; do url=$arg; done
printf '%s\n' \"$*\" >> \"$FAKE_CURL_LOG\"
case $url in
  *api.crossref.org*) mode=$FAKE_CROSSREF ;;
  *googleapis.com*) mode=$FAKE_BOOKS ;;
  *) printf 'https://publisher.example/article'; exit 0 ;;
esac
case $mode in
  ok-crossref) printf '{\"message\":{\"abstract\":\"Crossref abstract \\303\\251\"}}\n200' ;;
  ok-books) printf '{\"items\":[{\"volumeInfo\":{\"description\":\"Book description\"}}]}\n200' ;;
  missing) printf '{}\n404' ;;
  garbage) printf 'not json\n200' ;;
  *) exit 28 ;;
esac
"
  "Shell script that stands in for curl, answering by URL and environment.")

(defmacro tlon-bib-test-with-fake-curl (crossref books &rest body)
  "Run BODY with a fake curl answering Crossref with CROSSREF, Books with BOOKS.
BODY can read the curl invocations from the variable `curl-log'."
  (declare (indent 2))
  `(let* ((dir (make-temp-file "tlon-fake-curl-" t))
          (curl-log (expand-file-name "log" dir))
          (exec-path (cons dir exec-path))
          (process-environment
           (append (list (concat "FAKE_CURL_LOG=" curl-log)
                         (concat "FAKE_CROSSREF=" ,crossref)
                         (concat "FAKE_BOOKS=" ,books))
                   process-environment)))
     (unwind-protect
         (progn
           (with-temp-file (expand-file-name "curl" dir)
             (insert tlon-bib-test--fake-curl))
           (set-file-modes (expand-file-name "curl" dir) #o755)
           (cl-letf (((symbol-function 'url-retrieve-synchronously)
                      (lambda (&rest _) (ert-fail "Waited on the network")))
                     ((symbol-function 'call-process)
                      (lambda (&rest _) (ert-fail "Ran a blocking process"))))
             ,@body))
       (delete-directory dir t))))

(defun tlon-bib-test--lookup (doi isbn url)
  "Run `tlon-bib-fetch-abstract-async' on DOI, ISBN and URL; return its answer.
Fail if the callback ran before the function returned."
  (let (answer)
    (tlon-bib-fetch-abstract-async
     doi isbn url (lambda (value error) (setq answer (list :value value :error error))))
    (when (or doi isbn)
      (should-not answer))
    (with-timeout (10 (ert-fail "No answer"))
      (while (not answer) (accept-process-output nil 0.05)))
    answer))

(ert-deftest tlon-bib-fetch-abstract-async-decodes-crossref ()
  "Crossref answers are decoded as UTF-8 and requests carry the time limit."
  (tlon-bib-test-with-fake-curl "ok-crossref" "ok-books"
    (let* ((tlon-bib-abstract-fetch-timeout 7)
           (answer (tlon-bib-test--lookup "10.1/x" "123" nil))
           (call (with-temp-buffer (insert-file-contents curl-log) (buffer-string))))
      (should (equal answer '(:value "Crossref abstract é" :error nil)))
      (should (string-match-p "--disable --silent --globoff --max-time 7 " call))
      (should (string-match-p "api.crossref.org/works/10.1/x" call))
      (should-not (string-match-p "googleapis" call)))))

(ert-deftest tlon-bib-fetch-abstract-async-moves-past-missing-and-garbage ()
  "A missing record or unreadable answer moves on to Google Books."
  (dolist (crossref '("missing" "garbage"))
    (tlon-bib-test-with-fake-curl crossref "ok-books"
      (should (equal (tlon-bib-test--lookup "10.1/x" "123" nil)
                     '(:value "Book description" :error nil))))))

(ert-deftest tlon-bib-fetch-abstract-async-reports-failure-after-zotra ()
  "A failed source is reported when no other source finds an abstract."
  (tlon-bib-test-with-fake-curl "fail" "missing"
    (let (zotra-urls)
      (cl-letf (((symbol-function 'tlon-bib--zotra-abstract)
                 (lambda (url) (push url zotra-urls) nil)))
        (let ((answer (tlon-bib-test--lookup "10.1/x" "123" nil)))
          (should-not (plist-get answer :value))
          (should (eq (car (plist-get answer :error)) 'tlon-bib-fetch-error))
          (should (equal zotra-urls '("https://publisher.example/article"))))))))

(ert-deftest tlon-bib-fetch-abstract-async-zotra-uses-redirect ()
  "Zotra receives the entry URL and the address the DOI redirects to."
  (tlon-bib-test-with-fake-curl "missing" "missing"
    (let (zotra-urls)
      (cl-letf (((symbol-function 'tlon-bib--zotra-abstract)
                 (lambda (url)
                   (push url zotra-urls)
                   (when (string-prefix-p "https://publisher" url) "Zotra abstract"))))
        (should (equal (tlon-bib-test--lookup "10.1/x" nil "https://site.example/page")
                       '(:value "Zotra abstract" :error nil)))
        (should (equal (reverse zotra-urls)
                       '("https://site.example/page" "https://publisher.example/article")))))))

(ert-deftest tlon-bib-fetch-abstract-async-zotra-error-is-failure ()
  "A Zotra error other than a missing translator ends as a reported failure."
  (cl-letf (((symbol-function 'tlon-bib--zotra-abstract)
             (lambda (_) (user-error "JSON parse error: Unauthorized"))))
    (should (equal (tlon-bib-test--lookup nil nil "https://site.example/page")
                   '(:value nil :error (user-error "JSON parse error: Unauthorized"))))))

;;;; Batch driver

(defmacro tlon-bib-test-with-batch (&rest body)
  "Run BODY with a two-entry bib file and captured timers and lookups.
BODY can use `file', `timers' (a list of (FUNCTION . ARGS)), `lookups'
\(callbacks, newest first) and `run-timer', which runs the newest timer."
  (declare (indent 0))
  `(let* ((file (make-temp-file "tlon-batch-" nil ".bib"
                                "@article{First2026,\n  title = {First},\n  doi = {10.1/first},\n}\n\n@article{Second2026,\n  title = {Second},\n  doi = {10.1/second},\n}\n"))
          (tlon-batch-abstract-progress-file (make-temp-file "tlon-batch-progress-"))
          (tlon-ai-batch-fun nil)
          timers lookups)
     (cl-letf (((symbol-function 'run-with-idle-timer)
                (lambda (_secs _repeat fn &rest args) (push (cons fn args) timers)))
               ((symbol-function 'run-with-timer)
                (lambda (_secs _repeat fn &rest args) (push (cons fn args) timers)))
               ((symbol-function 'tlon-bib-fetch-abstract-async)
                (lambda (_doi _isbn _url callback) (push callback lookups))))
       (cl-flet ((run-timer () (let ((timer (pop timers))) (apply (car timer) (cdr timer)))))
         (unwind-protect
             (progn ,@body)
           (when tlon-batch-abstract--active-p (tlon-batch-abstract-stop))
           (delete-file file)
           (delete-file tlon-batch-abstract-progress-file))))))

(defun tlon-bib-test--work-abstract (key)
  "Return the abstract of KEY in the batch work buffer."
  (tlon-batch-abstract--call-at-entry
   key (lambda () (bibtex-extras-get-field "abstract"))))

(ert-deftest tlon-batch-abstract-non-ai-advances-from-answer ()
  "The non-AI pass waits for the background answer before the next entry."
  (tlon-bib-test-with-batch
    (tlon-batch-set-abstracts file 'non-ai)
    (run-timer)
    (should (= (length lookups) 1))
    (should-not timers)
    (funcall (car lookups) "Fresh abstract" nil)
    (should (equal (tlon-bib-test--work-abstract "First2026") "Fresh abstract."))
    (should (eq (caar timers) #'tlon-batch-abstract--non-ai-step))
    (with-temp-buffer
      (insert-file-contents file)
      (should (string-match-p "Fresh abstract" (buffer-string))))))

(ert-deftest tlon-batch-abstract-ignores-late-answer-after-stop ()
  "An answer for a stopped or replaced batch changes nothing."
  (tlon-bib-test-with-batch
    (tlon-batch-set-abstracts file 'non-ai)
    (run-timer)
    (let ((stale (car lookups)))
      (tlon-batch-abstract-stop)
      (funcall stale "Late abstract" nil)
      (should-not timers)
      (should-not (get-buffer tlon-batch-abstract--work-buffer-name))
      (tlon-batch-set-abstracts file 'non-ai)
      (run-timer)
      (funcall stale "Late abstract" nil)
      (should-not timers)
      (should-not (tlon-bib-test--work-abstract "First2026"))
      (funcall (car lookups) nil nil)
      (should (eq (caar timers) #'tlon-batch-abstract--non-ai-step)))
    (with-temp-buffer
      (insert-file-contents file)
      (should-not (string-match-p "Late abstract" (buffer-string))))))

(ert-deftest tlon-batch-abstract-both-falls-back-after-answer ()
  "The interleaved pass sends an entry to AI only after the lookup finds nothing."
  (tlon-bib-test-with-batch
    (let (fired)
      (cl-letf (((symbol-function 'ebib-extras-get-text-file) (lambda () "/tmp/source.txt"))
                ((symbol-function 'tlon-batch-abstract--file-too-large-p) #'ignore)
                ((symbol-function 'tlon-batch-abstract--both-fire-ai)
                 (lambda (key _num file _advance)
                   (setq fired (list key file (bibtex-extras-get-field "doi"))))))
        (tlon-batch-set-abstracts file 'both)
        (run-timer)
        (should-not fired)
        (funcall (car lookups) nil '(tlon-bib-fetch-error "Crossref" 28))
        (should (equal fired '("First2026" "/tmp/source.txt" "10.1/first")))))))

(provide 'tlon-bib-test)
;;; tlon-bib-test.el ends here
