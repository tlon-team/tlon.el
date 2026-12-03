;;; tlon-bib.el --- BibTeX related functionality -*- lexical-binding: t -*-

;; Copyright (C) 2025

;; Author: Pablo Stafforini
;; URL: https://github.com/tlon-team/tlon

;; This file is NOT part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; BibTeX related functionality.

;;; Code:

(require 'bibtex-extras)
(require 'citar-cache)
(require 'cl-lib)
(require 'gptel)
(require 'gptel-extras)
(require 'json)
(require 'seq)
(require 'shut-up)
(require 'subr-x)
(require 'tlon)
(require 'tlon-ai)
(require 'tlon-core)
(require 'transient)
(require 'url-util)

;;;; User options

(defgroup tlon-bib ()
  "BibTeX related functionality."
  :group 'tlon)

(defcustom tlon-abstract-overwrite 'ask
  "Whether to overwrite the abstract if already present."
  :type '(choice
	  (const :tag "Always overwrite" always)
	  (const :tag "Never overwrite" never)
	  (const :tag "Ask" ask)))

(defcustom tlon-bib-replace-citations-model
  '("Gemini" . gemini-pro-latest)
  "Model to use for replacing citations (`tlon-bib-replace-citations-in-file').
The value is a cons cell whose car is the backend and whose cdr is the model
itself. See `gptel-extras-ai-models' for the available options. If nil, use the
default `gptel-model'."
  :type '(cons (string :tag "Backend") (symbol :tag "Model"))
  :group 'tlon-bib)

(defcustom tlon-bib-add-missing-citations-model
  tlon-bib-replace-citations-model
  "Model to use for adding missing citations (`tlon-bib-add-missing-citations').
The value is a cons cell whose car is the backend and whose cdr is the model
itself. See `gptel-extras-ai-models' for the available options. If nil, use the
default `gptel-model'."
  :type '(cons (string :tag "Backend") (symbol :tag "Model"))
  :group 'tlon-bib)

(defcustom tlon-bib-replace-citations-max-concurrent 5
  "Number of org files to process simultaneously when replacing citations.
This option controls the batch size for
`tlon-bib-replace-citations-in-org-files-in-directory'."
  :type 'natnum
  :group 'tlon-bib)

;;;;; Batch abstract options

(defcustom tlon-batch-abstract-watchdog-timeout 180
  "Seconds before declaring a single AI abstract request stalled.
If a gptel callback has not fired within this many seconds, the
watchdog increments the generation counter (invalidating the stale
callback) and advances to the next entry."
  :type 'natnum
  :group 'tlon-bib)

(defcustom tlon-batch-abstract-max-backoff 120
  "Maximum backoff delay in seconds between retries after API errors."
  :type 'natnum
  :group 'tlon-bib)

(defcustom tlon-bib-uqbar-tools
  (file-name-concat paths-dir-tlon-repos "uqbar-tools" "uqbar-tools")
  "The `uqbar-tools' executable, which renders citations as the site does.
TTS staging also uses it to spell out numbers.
See the `citations' command in the uqbar-tools README."
  :type 'file
  :group 'tlon-bib)

(defcustom tlon-batch-abstract-circuit-breaker-threshold 5
  "Consecutive API errors before the circuit breaker trips.
When tripped, the batch pauses for
`tlon-batch-abstract-circuit-breaker-pause' seconds before resuming."
  :type 'natnum
  :group 'tlon-bib)

(defcustom tlon-batch-abstract-circuit-breaker-pause 300
  "Seconds to pause when the circuit breaker trips."
  :type 'natnum
  :group 'tlon-bib)

(defcustom tlon-batch-abstract-curl-max-time 300
  "Curl --max-time in seconds for AI requests during batch processing.
This is a hard ceiling on how long curl will wait for any single API
request.  Set to 0 to disable."
  :type 'natnum
  :group 'tlon-bib)

(defcustom tlon-batch-abstract-progress-file
  (file-name-concat tlon-package-dir "tlon-batch-abstract-progress.el")
  "File where the batch abstract queue is persisted for crash recovery."
  :type 'file
  :group 'tlon-bib)

(define-obsolete-variable-alias 'tlon-batch-abstract-non-ai-timeout
  'tlon-bib-abstract-fetch-timeout "2.0.0")

(defcustom tlon-bib-abstract-fetch-timeout 30
  "Seconds each background abstract request may take.
This is the `curl' --max-time of every request made by
`tlon-bib-fetch-abstract-async': the Crossref and Google Books lookups and
the DOI redirect that precedes the Zotra lookup.  Background callers, such
as the batch driver and captured Ebib operations, use that function."
  :type 'natnum
  :group 'tlon-bib)

(defcustom tlon-batch-abstract-max-file-bytes (* 5 1024 1024)
  "Skip linked files larger than this many bytes during the AI pass.
Converting very large PDFs with `pdftotext' blocks Emacs's main thread
for as long as the conversion runs (potentially minutes).  When a
candidate file exceeds this threshold, the batch driver logs a
\"too large\" message and moves on.  Set to 0 to disable the cap."
  :type 'natnum
  :group 'tlon-bib)

;;;; Variables

;;;;; Files

(defconst tlon-bib-excluded-keys-file
  (file-name-concat tlon-package-dir "tlon-excluded-keys.el")
  "File where the excluded keys are persisted.")

;;;;; Locators

(defconst tlon-locators
  '(("book" . "bk.")
    ("chapter" . "chap.")
    ("column" . "col.")
    ("figure" . "fig.")
    ("folio" . "fol.")
    ("line" . "l.")
    ("note" . "n.")
    ("number" . "no.")
    ("opus" . "op.")
    ("page" . "p.")
    ("paragraph" . "para.")
    ("part" . "pt.")
    ("section" . "sec.")
    ("sub verbo" . "s.v.")
    ("verse" . "v.")
    ("volume" . "vol.")
    ("books" . "bks.")
    ("chapters" . "chaps.")
    ("columns" . "cols.")
    ("figures" . "figs.")
    ("folios" . "fols.")
    ("numbers" . "nos.")
    ("lines" . "ll.")
    ("notes" . "nn.")
    ("opera" . "opp.")
    ("pages" . "pp.")
    ("paragraphs" . "paras.")
    ("parts" . "pts.")
    ("sections" . "secs.")
    ("sub verbis" . "s.vv.")
    ("verses" . "vv.")
    ("volumes" . "vols."))
  "Alist of locators and their abbreviations.")

;;;;; Citation styles

(defconst tlon-bib-pandoc-cite-pattern-long
  "\\[-?@\\(?:{\\(?1:.*?\\)}\\|\\(?1:[[:alnum:]_][[:alnum:]]*\\(?:[:.#$%&+?<>~/-][[:alnum:]]+\\)*\\)\\(?:, \\(?2:.*?\\)\\)?\\)\\]"
  "Regular expression for a \"long\" Pandoc citation key.

Group 1 captures the key. Group 2 captures the locator(s), if present. Based on
`citar-markdown-citation-key-regexp'.")

(defconst tlon-bib-pandoc-cite-pattern-short
  (concat "<cite>" tlon-bib-pandoc-cite-pattern-long "</cite>")
  "Regular expression for a \"short\" Pandoc citation key.

Group 1 captures the key. Group 2 captures the locator(s), if present. Based on
`citar-markdown-citation-key-regexp'.")

(defconst tlon-bib-pandoc-cite-pattern
  (concat "\\(?:<cite>\\)?" tlon-bib-pandoc-cite-pattern-long "\\(?:</cite>\\)?")
  "Regular expression for a Pandoc citation key.

Group 1 captures the key. Group 2 captures the locator(s), if present. Based on
`citar-markdown-citation-key-regexp'.")

;;;;; Regexp patterns

(defconst tlon-regexp-locator-in-citation
  (format "\\(?2:, \\(?:%s\\).*?\\)"
	  (mapconcat (lambda (locator)
		       (regexp-quote (cdr locator)))
		     tlon-locators "\\|"))
  "Regexp to match one or more locators in a citation.")

(defconst tlon-regexp-expanded-citation-formatter-with-locators
  (format "^[[:alnum:]]*?, [[:alnum:]& ]*? ([[:digit:]]\\{4\\}) %%s\\(?:%s\\|\\(, .*?\\)\\)*$"
	  tlon-regexp-locator-in-citation)
  "Formatter for a regexp pattern to match expanded citations, handling locators.
NOTE: This is not working correctly.")

(defconst tlon-regexp-expanded-citation-formatter
  "^[[:alnum:]]*?, [[:alnum:]& ]*? ([[:digit:]]\\{4\\}) %%s.*$"
  "Formatter for a regexp pattern to match expanded citations, handling locators.
NOTE: This is not working correctly.")

(defvar tlon-md-regexp-link-formatter "tlon-md")
(defconst tlon-regexp-expanded-citation-with-link
  (format tlon-regexp-expanded-citation-formatter
	  (format tlon-md-regexp-link-formatter "" "" "1" "" "" "" "" ""))
  "Regexp to match a citation whose title has a link in our \"long\" style.
The capture group 3 contains the title of the work.")

(defconst tlon-regexp-expanded-citation-with-no-link
  (format tlon-regexp-expanded-citation-formatter "[\"“'‘\\*]?\\(?1:.*?\\)[\"”'’\\*]")
  "Regexp to match a citation whose title has no link in our \"long\" style.
The capture group 3 contains the title of the work.")

;;;;;; Reports

(defvar tlon-bib-excluded-keys nil
  "List of keys of entries that do not need an abstract.
Keys in this list are excluded from the list of entries missing an abstract
generated by `tlon-bib-entries-report'.")

;;;; Functions

;;;;; General

;;;###autoload
(defun tlon-ensure-bib ()
  "Ensure that the current buffer is in a BibTeX-related mode."
  (unless (derived-mode-p 'bibtex-mode 'ebib-entry-mode 'ebib-index-mode)
    (user-error "Not in a BibTeX-related mode")))

;;;###autoload
(defun tlon-ensure-bibtex ()
  "Ensure that the current buffer is in `bibtex-mode'."
  (unless (derived-mode-p 'bibtex-mode)
    (user-error "Not in `bibtex-mode'")))

(defun tlon-get-key-at-point ()
  "If there is a bibtex key at point, return it."
  (pcase major-mode
    ((or 'ebib-index-mode 'ebib-entry-mode) (ebib--get-key-at-point))
    ('bibtex-mode (bibtex-extras-get-key))))

;;;;; Fetch fields

(declare-function ebib-extras-get-field "ebib-extras")
(declare-function tlon-ai-batch-continue "tlon-ai")
;;;###autoload
(defun tlon-fetch-and-set-abstract (&optional interactive-p preserve-existing)
  "Fetch the abstract of the entry at point and set it as the new value.
We use CrossRef for DOIs, Google Books for ISBN and Zotero for URLs.

When the entry already contains an abstract, prompt the user for
confirmation.  Bypass this prompt if `tlon-abstract-overwrite' is either
`always' or `never'; if so, the new abstract will, or will not, replace
the existing one, respectively.

When INTERACTIVE-P is non-nil (which the `interactive' spec sets to t),
`tlon-ai-batch-fun' is set, and the buffer is a file-visiting
`bibtex-mode' buffer, dispatch to `tlon-batch-set-abstracts'
(background, strategy `non-ai') instead of processing the entry at
point.  PRESERVE-EXISTING skips existing abstracts without prompting, including
ones added while fetching.

Otherwise, when `tlon-ai-batch-fun' is set, the entry belongs to the legacy
per-entry batch, whose later steps run from timers: look it up in the
background with `tlon-fetch-and-set-abstract--single-async' and return nil.
Without it, look the entry up synchronously and return non-nil if an
abstract was found."
  (interactive (list t))
  (cond
   ((tlon-bib--should-dispatch-to-batch-p interactive-p)
    (tlon-batch-set-abstracts (buffer-file-name) 'non-ai))
   (tlon-ai-batch-fun
    (let ((buffer (current-buffer)))
      (tlon-fetch-and-set-abstract--single-async
       preserve-existing
       (lambda (_status) (tlon-bib--continue-abstract-batch buffer))))
    nil)
   (t (tlon-fetch-and-set-abstract--single preserve-existing))))

(defun tlon-bib--should-dispatch-to-batch-p (interactive-p)
  "Return non-nil if the calling command should hand off to the batch driver.
INTERACTIVE-P must be non-nil for dispatch to be considered."
  (and interactive-p
       tlon-ai-batch-fun
       (derived-mode-p 'bibtex-mode)
       (buffer-file-name)))

(defun tlon-fetch-and-set-abstract--single (&optional preserve-existing)
  "Fetch and set the abstract at point, honoring PRESERVE-EXISTING.
The lookup waits on the network, so only commands may use it.  Return
non-nil if an abstract was found."
  (when-let ((request (tlon-bib--abstract-request-at-point preserve-existing)))
    (tlon-bib--apply-fetched-abstract
     request (tlon-bib--fetch-abstract (plist-get request :doi)
				       (plist-get request :isbn)
				       (plist-get request :url)))))

(defun tlon-fetch-and-set-abstract--single-async (preserve-existing callback)
  "Look up the abstract at point in the background and set it.
PRESERVE-EXISTING is as in `tlon-fetch-and-set-abstract'.  CALLBACK is
called once with the symbol `found', `missing' (no source had an abstract,
or the entry may not be changed) or `failed' (a source failed and none had
an abstract, or the entry changed while fetching).  A failure is reported
in the echo area."
  (if-let ((request (tlon-bib--abstract-request-at-point preserve-existing)))
      (tlon-bib-fetch-abstract-async
       (plist-get request :doi) (plist-get request :isbn) (plist-get request :url)
       (lambda (value error)
	 (funcall callback
		  (condition-case err
		      (progn
			(when (and error (not value))
			  (signal (car error) (cdr error)))
			(if (tlon-bib--apply-fetched-abstract request value)
			    'found
			  'missing))
		    (error
		     (message "Abstract lookup for `%s' failed: %s"
			      (plist-get request :key) (error-message-string err))
		     'failed)))))
    (funcall callback 'missing)))

(defun tlon-bib--abstract-request-at-point (preserve-existing)
  "Return the abstract lookup request for the entry at point.
Return nil if `tlon-abstract-may-proceed-p', given PRESERVE-EXISTING, does
not allow it.  The request is a plist of the entry's :doi, :isbn, :url and
:key, the :buffer and Ebib :db it was read from, its field :setter and
:preserve-existing."
  (cl-destructuring-bind (get-field set-field) (tlon-bib--field-accessors)
    (when (tlon-abstract-may-proceed-p preserve-existing)
      (list :doi (funcall get-field "doi")
	    :isbn (funcall get-field "isbn")
	    :url (funcall get-field "url")
	    :key (tlon-get-key-at-point)
	    :buffer (current-buffer)
	    :db (and (eq major-mode 'ebib-entry-mode) ebib--cur-db)
	    :setter set-field
	    :preserve-existing preserve-existing))))

(defun tlon-bib--apply-fetched-abstract (request value)
  "Set VALUE as the abstract of the entry described by REQUEST.
Signal a `user-error' if that entry is no longer at point in its buffer.
Return non-nil if VALUE is non-nil, even if an abstract added meanwhile
is preserved."
  (let ((key (plist-get request :key))
	(buffer (plist-get request :buffer))
	(db (plist-get request :db)))
    (if (not value)
	(progn
	  (message "Could not find abstract for `%s' using non-AI methods" key)
	  nil)
      (unless (buffer-live-p buffer)
	(user-error "Abstract target buffer was killed while fetching"))
      (with-current-buffer buffer
	(when (or (and db (not (eq db ebib--cur-db)))
		  (not (equal key (tlon-get-key-at-point))))
	  (user-error "Abstract target entry changed while fetching"))
	(if (or (not (plist-get request :preserve-existing))
		(tlon-abstract-may-proceed-p t))
	    (progn
	      (funcall (plist-get request :setter) "abstract"
		       (tlon-abstract-cleanup value))
	      (message "Set abstract of `%s'" key))
	  (message "Preserved existing abstract of `%s'" key)))
      t)))

(defun tlon-bib--continue-abstract-batch (buffer)
  "Move to the next entry of BUFFER if the legacy batch runs this command.
The legacy batch is the one `tlon-ai-batch-continue' drives when
`tlon-ai-batch-fun' is `tlon-fetch-and-set-abstract'."
  (when (eq tlon-ai-batch-fun 'tlon-fetch-and-set-abstract)
    (run-with-idle-timer 0 nil (lambda ()
				 (when (buffer-live-p buffer)
				   (with-current-buffer buffer
				     (tlon-ai-batch-continue)))))))

(defun tlon-bib--fetch-abstract (doi isbn url)
  "Fetch an abstract using the DOI, ISBN or URL, in the standard order."
  (or (tlon-fetch-abstract-from-crossref doi)
      (tlon-fetch-abstract-from-google-books isbn)
      (tlon-fetch-abstract-with-zotra url doi)))

(defvar tlon-ai-batch-fun)
(autoload 'zotra-extras-fetch-field "zotra-extras")
(defun tlon-fetch-abstract-with-zotra (url doi)
  "Return the abstract of the work with URL or DOI.
Give up after five seconds per request.  An unsupported translator returns
nil; other errors remain visible."
  (when-let ((id (or url doi)))
    (message "Trying to find abstract for %s with zotra..." id)
    (let* ((doi (when doi (tlon-fetch-url-from-doi doi))))
      (if-let ((abstract (tlon-bib--zotra-abstract-from-urls url doi)))
	  abstract
	(progn (message "No abstract found.") nil)))))

(defun tlon-bib--zotra-abstract-from-urls (url doi-url)
  "Return the first Zotra abstract found for URL or DOI-URL, or nil.
DOI-URL is the address a DOI redirects to.  Links to PDF files are skipped."
  (catch 'found
    (dolist (field (list url (unless (and url doi-url (string= url doi-url))
			       doi-url)))
      (when (and field
		 (not (string-match-p "\\.pdf$" field)))
	(when-let ((abstract (tlon-bib--zotra-abstract field)))
	  (throw 'found abstract))))))

(defun tlon-bib--zotra-abstract (url)
  "Fetch an abstract from URL, treating an unsupported translator as absent."
  (condition-case err
      (shut-up (zotra-extras-fetch-field "abstract" url nil 5))
    (user-error
     (if (equal (cadr err)
                "JSON parse error: No items returned from any translator")
         (progn (message "No Zotra translator returned metadata for %s" url) nil)
       (signal (car err) (cdr err))))))

;; TODO: submit as pull request to `doi-utils'?
;; `doi-utils-get-redirect' doesn't work
;; note that my function doesn't always return the final target of the redirect
;; because they sometimes use JavaScript; see id:1ED71E19-1CE4-4221-8880-AFFD799E34F0
(defvar doi-utils-dx-doi-org-url)
(defun tlon-fetch-url-from-doi (doi)
  "Fetch the URL from a DOI."
  (require 'doi-utils)
  (with-temp-buffer
    (call-process "curl" nil t nil
		  "-ILs" (concat doi-utils-dx-doi-org-url doi))
    (goto-char (point-max))
    (when-let ((final-url
		;; with multiple redirects, we want to get the final URL
		(when (search-backward-regexp "Location: \\(.*\\)" nil t)
		  (match-string 1))))
      (string-trim-right final-url "[\r\n]"))))

(defun tlon-bib--fetch-abstract-synchronously (url extract-fn &optional source-label)
  "Fetch URL synchronously, parse JSON, and return the result of EXTRACT-FN.
EXTRACT-FN receives the parsed JSON plist and should return the abstract
string or nil.  SOURCE-LABEL is used in messages (e.g. \"Crossref\")."
  (ignore source-label)
  (let ((buf (shut-up (url-retrieve-synchronously url))))
    (unwind-protect
        (when buf
          (with-current-buffer buf
            (goto-char (point-min))
            (when (search-forward-regexp "HTTP/.* \\(2[0-9][0-9]\\)" nil t)
              (re-search-forward "^$")
              (delete-region (point) (point-min))
              (set-buffer-multibyte t)
              (set-buffer-file-coding-system 'utf-8)
              (let* ((json-object-type 'plist)
                     (json-array-type 'list)
                     (json (json-read)))
                (funcall extract-fn json)))))
      (when (buffer-live-p buf) (kill-buffer buf)))))

(defun tlon-fetch-abstract-from-crossref (doi)
  "Return the abstract of the work with DOI."
  (when doi
    (message "Trying to find abstract for %s with Crossref..." doi)
    (or (tlon-bib--fetch-abstract-synchronously
         (format "https://api.crossref.org/works/%s" doi)
         (lambda (json) (plist-get (plist-get json :message) :abstract))
         "Crossref")
        (progn (message "No abstract found.") nil))))

(defun tlon-fetch-abstract-from-google-books (isbn)
  "Return the abstract of the book with ISBN, timing out after 5 seconds."
  (when isbn
    (with-timeout (5 (message "Timeout while fetching abstract") nil)
      (message "Trying to find abstract for %s with Google Books..." isbn)
      (or (tlon-bib--fetch-abstract-synchronously
           (format "https://www.googleapis.com/books/v1/volumes?q=isbn:%s" isbn)
           (lambda (json)
             (when-let* ((items (plist-get json :items))
                         (vol (plist-get (car items) :volumeInfo)))
               (plist-get vol :description)))
           "Google Books")
          (progn (message "No abstract found.") nil)))))

;;;;; Background abstract lookup

(define-error 'tlon-bib-fetch-error "Abstract source request failed")

(defun tlon-bib-fetch-abstract-async (doi isbn url callback)
  "Look up an abstract by DOI, ISBN or URL without blocking Emacs.
Try Crossref with DOI, then Google Books with ISBN, then Zotra with URL
or the address DOI redirects to, and stop at the first abstract found.
Each network request runs in a `curl' subprocess limited to
`tlon-bib-abstract-fetch-timeout' seconds, so timers, process sentinels
and hooks may call this function.  Zotra itself only queries the local
translation server, for at most five seconds.

CALLBACK is called once with two arguments: the abstract, or nil, and an
error condition, or nil.  The error is non-nil only when no abstract was
found and a source failed: the request failed or timed out, the answer
could not be read, or Zotra signaled an error other than finding no
translator.  A source that has no record for the work is not a failure.
Failures are logged to *Messages* without showing them, and the next
source is tried."
  (tlon-bib--abstract-chain
   (list (lambda (next) (tlon-bib--crossref-abstract-async doi next))
	 (lambda (next) (tlon-bib--google-books-abstract-async isbn next))
	 (lambda (next) (tlon-bib--zotra-abstract-async url doi next)))
   nil callback))

(defun tlon-bib--abstract-chain (steps error callback)
  "Run STEPS in turn until one finds an abstract, then call CALLBACK.
Each step is a function of one argument, NEXT, which it calls once with
the abstract or nil and, if its source failed, an error condition.  ERROR
is the first failure so far.  CALLBACK receives the abstract and nil, or
nil and ERROR."
  (if (null steps)
      (funcall callback nil error)
    (let ((done nil))
      (cl-flet ((next (abstract &optional failure)
		  (unless done
		    (setq done t)
		    (if (tlon-bib--nonblank-string-p abstract)
			(funcall callback abstract nil)
		      (tlon-bib--abstract-chain (cdr steps) (or error failure)
						callback)))))
	(condition-case err
	    (funcall (car steps) #'next)
	  (error
	   (if done
	       (signal (car err) (cdr err))
	     (tlon-bib--log-quietly "Abstract lookup step failed (%s)" (car err))
	     (next nil err))))))))

(defun tlon-bib--nonblank-string-p (object)
  "Return non-nil if OBJECT is a string with a non-whitespace character."
  (and (stringp object) (not (string-empty-p (string-trim object)))))

(defun tlon-bib--log-quietly (format-string &rest args)
  "Log FORMAT-STRING with ARGS to *Messages* without showing it."
  (let ((inhibit-message t))
    (apply #'message format-string args)))

(defun tlon-bib--crossref-abstract-async (doi callback)
  "Look up the Crossref abstract of DOI and pass it to CALLBACK.
CALLBACK receives the abstract or nil, and an error condition or nil."
  (if (not doi)
      (funcall callback nil nil)
    (tlon-bib--curl-json-async
     (format "https://api.crossref.org/works/%s" doi) "Crossref"
     (lambda (json) (plist-get (plist-get json :message) :abstract))
     callback)))

(defun tlon-bib--google-books-abstract-async (isbn callback)
  "Look up the Google Books description of ISBN and pass it to CALLBACK.
CALLBACK receives the description or nil, and an error condition or nil."
  (if (not isbn)
      (funcall callback nil nil)
    (tlon-bib--curl-json-async
     (format "https://www.googleapis.com/books/v1/volumes?q=isbn:%s"
	     (url-hexify-string isbn))
     "Google Books"
     (lambda (json)
       (plist-get (plist-get (car (plist-get json :items)) :volumeInfo)
		  :description))
     callback)))

(defun tlon-bib--zotra-abstract-async (url doi callback)
  "Look up a Zotra abstract for URL or DOI and pass it to CALLBACK.
The address DOI redirects to is found in the background first.  CALLBACK
receives the abstract or nil, and an error condition or nil."
  (cond
   ((not (or url doi)) (funcall callback nil nil))
   (doi (tlon-bib--doi-redirect-async
	 doi (lambda (doi-url) (tlon-bib--zotra-lookup url doi-url callback))))
   (t (tlon-bib--zotra-lookup url nil callback))))

(defun tlon-bib--zotra-lookup (url doi-url callback)
  "Pass the Zotra abstract for URL or DOI-URL to CALLBACK.
CALLBACK receives the abstract or nil, and the error Zotra signaled or nil."
  (let (abstract failure)
    (condition-case err
	(let ((inhibit-message t))
	  (setq abstract (tlon-bib--zotra-abstract-from-urls url doi-url)))
      (error
       (tlon-bib--log-quietly "Zotra abstract lookup failed (%s)" (car err))
       (setq failure err)))
    (funcall callback abstract failure)))

(defvar doi-utils-dx-doi-org-url)
(defun tlon-bib--doi-redirect-async (doi callback)
  "Pass the address DOI redirects to, or nil, to CALLBACK."
  (require 'doi-utils)
  (let ((start (concat doi-utils-dx-doi-org-url doi)))
    (tlon-bib--curl-async
     (list "--head" "--location" "--output" null-device
	   "--write-out" "%{url_effective}" start)
     "DOI redirect"
     (lambda (output)
       (let ((final (string-trim output)))
	 (unless (or (string-empty-p final) (string= final start))
	   final)))
     (lambda (final-url _error) (funcall callback final-url)))))

(defun tlon-bib--curl-json-async (url label extract callback)
  "Request URL in the background and pass part of its JSON to CALLBACK.
LABEL names the source in log messages.  EXTRACT is called with the
answer parsed as a plist whose arrays are lists, and its value is the
first argument of CALLBACK.  A 404 answer gives nil; any other answer
outside 2xx, or JSON that cannot be read, gives nil and an error
condition as the second argument."
  (tlon-bib--curl-async
   (list "--write-out" "\n%{http_code}" url) label
   (lambda (output) (tlon-bib--json-response output label extract))
   callback))

(defun tlon-bib--json-response (output label extract)
  "Return EXTRACT applied to the JSON body in curl OUTPUT.
OUTPUT ends with a newline and the HTTP status.  Return nil for status
404 and signal `tlon-bib-fetch-error', citing LABEL, for any other status
outside 2xx."
  (let* ((end (string-match "\n\\([0-9]+\\)\\'" output))
	 (status (and end (string-to-number (match-string 1 output)))))
    (cond
     ((and status (<= 200 status 299))
      (funcall extract (json-parse-string (substring output 0 end)
					  :object-type 'plist
					  :array-type 'list
					  :null-object nil
					  :false-object nil)))
     ((eql status 404) nil)
     (t (signal 'tlon-bib-fetch-error (list label status))))))

(defun tlon-bib--curl-async (args label extract callback)
  "Run `curl' with ARGS in the background, then call CALLBACK.
ARGS follow options that silence curl, turn off URL globbing and limit
the request to `tlon-bib-abstract-fetch-timeout' seconds.  LABEL names the
request in log messages.  When curl succeeds, EXTRACT is called with its
output decoded as UTF-8, and its value is the first argument of CALLBACK.
The second argument is nil, or an error condition when curl could not
run or failed, or EXTRACT signaled; the first is then nil.  Failures are
logged to *Messages* without showing them."
  (let ((buffer (generate-new-buffer " *tlon-bib-curl*" t))
	(default-directory temporary-file-directory))
    (with-current-buffer buffer (set-buffer-multibyte nil))
    (condition-case err
	(make-process
	 :name "tlon-bib-curl"
	 :buffer buffer
	 :command (append (list "curl" "--disable" "--silent" "--globoff"
				"--max-time"
				(number-to-string tlon-bib-abstract-fetch-timeout))
			  args)
	 :coding 'binary
	 :connection-type 'pipe
	 :noquery t
	 :sentinel (lambda (process _event)
		     (tlon-bib--curl-sentinel process label extract callback)))
      (error
       (kill-buffer buffer)
       (tlon-bib--log-quietly "%s request could not start (%s)" label (car err))
       (funcall callback nil err)))))

(defun tlon-bib--curl-sentinel (process label extract callback)
  "Pass the result of the finished curl PROCESS to CALLBACK.
LABEL, EXTRACT and CALLBACK are as in `tlon-bib--curl-async'."
  (when (memq (process-status process) '(exit signal))
    (let ((buffer (process-buffer process))
	  (status (process-exit-status process))
	  value failure)
      (unwind-protect
	  (condition-case err
	      (if (and (eq (process-status process) 'exit) (zerop status))
		  (setq value (funcall extract
				       (decode-coding-string
					(with-current-buffer buffer (buffer-string))
					'utf-8)))
		(signal 'tlon-bib-fetch-error (list label "curl exit" status)))
	    (error
	     (tlon-bib--log-quietly "%s request failed: %S" label err)
	     (setq failure err)))
	(when (buffer-live-p buffer) (kill-buffer buffer)))
      (funcall callback value failure))))

(defun tlon-abstract-may-proceed-p (&optional preserve-existing)
  "Return t iff abstract processing may proceed.
PRESERVE-EXISTING refuses to replace a nonempty abstract without prompting."
  (if (derived-mode-p 'bibtex-mode 'ebib-entry-mode)
      (let* ((get-field (tlon-bib--get-field-fn))
	     (abstract (funcall get-field "abstract")))
	(if (and (not (and preserve-existing
	                  (stringp abstract)
	                  (not (string-empty-p (string-trim abstract)))))
	         (or
	     (eq tlon-abstract-overwrite 'always)
	     (not (and (stringp abstract)
	               (not (string-empty-p (string-trim abstract)))))
	     (unless (eq tlon-abstract-overwrite 'never)
	       (y-or-n-p "Abstract already exists. Overwrite?"))))
	    t
	  (message "Skipping: `%s' already contains an abstract." (tlon-get-key-at-point))
	  nil))
    (derived-mode-p 'text-mode 'pdf-view-mode 'eww-mode)))

(declare-function ebib-extras-get-or-fetch-id-or-url "ebib-extras")
(defun tlon-fetch-field-with-zotra (field &optional id-or-url no-error)
  "Fetch the value of FIELD from the ID-OR-URL of the entry at point.
IF ID-OR-URL is nil, try to get it or fetch it. If NO-ERROR is non-nil, handle
errors gracefully."
  (let* ((id-or-url (or id-or-url (ebib-extras-get-or-fetch-id-or-url))))
    (zotra-extras-fetch-field field id-or-url no-error)))

(defun tlon-abstract-cleanup (string)
  "Clean up raw abstract consisting of STRING."
  ;; remove a bunch of stuff
  (dolist (regexp '("<[^>]+>" ; XML tags
		    "{\\\\textless}.?p{\\\\textgreater}" ; LaTeX tag
		    "^\\(?:summary\\|abstract\\)\\(:? ?\\)" ; extraneous leading words
		    )
		  string)
    (setq string (replace-regexp-in-string regexp "" string)))
  ;; add a period at the end of the abstract if missing
  (replace-regexp-in-string "\\([^\\.]\\)$" "\\1." string))

;;;;; Batch abstract

(defconst tlon-batch-abstract--work-buffer-name " *tlon-batch-abstract-work*"
  "Name of the hidden buffer used as the batch driver's scratch copy.
The leading space hides it from the buffer list.")

(defconst tlon-batch-abstract--log-buffer-name "*tlon-batch-abstract-log*"
  "Name of the log buffer where batch progress is written.")

(defvar tlon-batch-abstract--queue nil
  "Queue of keys awaiting AI abstract processing.")

(defvar tlon-batch-abstract--total 0
  "Total entries queued for AI abstract processing.")

(defvar tlon-batch-abstract--ai-done 0
  "Count of AI abstracts successfully set.")

(defvar tlon-batch-abstract--non-ai-queue nil
  "Queue of keys awaiting non-AI processing.")

(defvar tlon-batch-abstract--non-ai-total 0
  "Total entries scheduled for the non-AI pass.")

(defvar tlon-batch-abstract--counters nil
  "Plist of running counters for the current batch.
Keys: `:non-ai-set', `:non-ai-fail', `:ai-queued'.")

(defvar tlon-batch-abstract--strategy nil
  "Strategy of the current batch: one of `non-ai', `ai', or `both'.")

(defvar tlon-batch-abstract--generation 0
  "Monotonically increasing counter tagging each request of a batch.
Each batch run and each watchdog timeout increments it, so that callbacks
of requests made before then are silently dropped.")

(defvar tlon-batch-abstract--watchdog-timer nil
  "Timer object for the current watchdog, or nil when no request is in flight.")

(defvar tlon-batch-abstract--backoff-delay 1
  "Current backoff delay in seconds.
Doubles on each consecutive error, resets to 1 on success.  Capped at
`tlon-batch-abstract-max-backoff'.")

(defvar tlon-batch-abstract--consecutive-errors 0
  "Number of consecutive API errors, used by the circuit breaker.")

(defvar tlon-batch-abstract--saved-curl-args nil
  "Saved value of `gptel-curl-extra-args' before batch override.
Stored as a one-element list so that a saved nil is distinguishable from
\"not saved\".")

(defvar tlon-batch-abstract--saved-batch-fun nil
  "Saved value of `tlon-ai-batch-fun' before batch override.
Stored as a one-element list so that a saved nil is distinguishable from
\"not saved\".  While a background batch is active, `tlon-ai-batch-fun'
is set to nil so that stale callbacks from the legacy iteration path no
longer restart themselves.")

(defvar tlon-batch-abstract--bib-file nil
  "Absolute path of the bib file being processed.")

(defvar tlon-batch-abstract--active-p nil
  "Non-nil when a batch is currently running.")

(defvar tlon-batch-abstract--retry-key nil
  "Key to retry after a rate-limit or transient error.
When non-nil, the next queue pop is skipped and this key is retried.")

(defvar tlon-batch-abstract--start-key nil
  "If non-nil, the batch includes only entries from this key onward.
Set from the key at point when the batch is kicked off interactively
from a BibTeX buffer, so the run starts where the user's cursor is.")

(defvar tlon-batch-abstract--pending-advance nil
  "Zero-arg closure set by the `both' pipeline while an AI request is
in flight.  Invoked by `tlon-batch-abstract--both-watchdog-fired' to
advance to the next entry when a gptel request stalls past
`tlon-batch-abstract-watchdog-timeout'.")

(declare-function tlon-make-gptel-request "tlon-ai")
(declare-function tlon-ai-summarize-set-bibtex-abstract "tlon-ai")
(declare-function bibtex-set-field "bibtex")
(defvar tlon-ai-get-abstract-prompts)
(defvar tlon-ai-summarization-model)
(defvar tlon-ai-batch-fun)

;;;###autoload
(defun tlon-batch-set-abstracts (&optional file strategy start-key)
  "Add abstracts to entries in FILE that lack one.
STRATEGY is one of the symbols `non-ai', `ai', or `both' (the default).
When called interactively, FILE defaults to the current buffer's file when
it is in `bibtex-mode', otherwise it is read from the minibuffer.

If START-KEY is non-nil, the batch processes only entries from that
key onward in buffer order; earlier entries are ignored.  When called
interactively from a BibTeX buffer, this defaults to the key at point
so the run starts where the user's cursor is.

The command returns immediately; work runs in the background on a hidden
copy of the file.  Progress is written to
`*tlon-batch-abstract-log*' (shown with
`tlon-batch-abstract-show-log') and to
`tlon-batch-abstract-progress-file'.  If the AI pass crashes or is
interrupted, it can be resumed with `tlon-batch-abstract-resume'."
  (interactive)
  (when tlon-batch-abstract--active-p
    (user-error "A batch is already running"))
  (let* ((file (or file
		   (and (derived-mode-p 'bibtex-mode) (buffer-file-name))
		   (read-file-name "Bib file: " nil nil t nil
				   (lambda (f)
				     (or (file-directory-p f)
					 (string-suffix-p ".bib" f))))))
	 (strategy (or strategy 'both))
	 (start-key (or start-key
			(and (derived-mode-p 'bibtex-mode)
			     (ignore-errors (tlon-get-key-at-point))))))
    (setq tlon-batch-abstract--bib-file (abbreviate-file-name file)
	  tlon-batch-abstract--strategy strategy
	  tlon-batch-abstract--start-key start-key)
    (tlon-batch-abstract--check-user-buffer)
    (tlon-batch-abstract--work-buffer)
    (setq tlon-batch-abstract--counters
	  (list :non-ai-set 0 :non-ai-fail 0 :ai-queued 0)
	  tlon-batch-abstract--queue nil
	  tlon-batch-abstract--total 0
	  tlon-batch-abstract--ai-done 0
	  tlon-batch-abstract--non-ai-queue nil
	  tlon-batch-abstract--non-ai-total 0)
    (tlon-batch-abstract--setup)
    (tlon-batch-abstract--log
     "Starting batch (strategy: %s, file: %s%s)"
     strategy file
     (if start-key (format ", from: %s" start-key) ""))
    (tlon-batch-abstract--kick-off-strategy strategy)
    (message "Batch started in background; see %s for progress"
	     tlon-batch-abstract--log-buffer-name)))

(defun tlon-batch-abstract--kick-off-strategy (strategy)
  "Launch the appropriate pipeline for STRATEGY."
  (pcase strategy
    ('non-ai
     (tlon-batch-abstract--non-ai-prepare)
     (run-with-idle-timer 0 nil #'tlon-batch-abstract--non-ai-step
			  #'tlon-batch-abstract--finish-non-ai-only))
    ('ai
     (tlon-batch-abstract--ai-collect-from-work-buffer)
     (setq tlon-batch-abstract--total (length tlon-batch-abstract--queue))
     (tlon-batch-abstract--log "Queued %d entries for AI"
			       tlon-batch-abstract--total)
     (tlon-batch-abstract--progress-save)
     (if (zerop tlon-batch-abstract--total)
	 (tlon-batch-abstract--finish)
       (tlon-batch-abstract--process-ai-queue)))
    (_
     (tlon-batch-abstract--non-ai-prepare)
     (run-with-idle-timer 0 nil #'tlon-batch-abstract--both-step
			  #'tlon-batch-abstract--finish-both))))

;;;###autoload
(defun tlon-batch-abstract-resume ()
  "Resume an AI batch abstract run from the last saved progress file."
  (interactive)
  (when tlon-batch-abstract--active-p
    (user-error "A batch is already running"))
  (let ((progress (tlon-batch-abstract--progress-load)))
    (unless progress
      (user-error "No progress file found at %s"
		  tlon-batch-abstract-progress-file))
    (tlon-batch-abstract--resume-from-progress progress)))

;;;###autoload
(defun tlon-batch-abstract-stop ()
  "Cancel the running batch, if any.
The progress file is preserved so the AI pass can later be resumed via
`tlon-batch-abstract-resume'."
  (interactive)
  (if (not tlon-batch-abstract--active-p)
      (message "No batch is running")
    (tlon-batch-abstract--log "Batch stopped by user")
    (tlon-batch-abstract--save-work-buffer)
    (tlon-batch-abstract--sync-user-buffer)
    (tlon-batch-abstract--cleanup)
    (tlon-batch-abstract--kill-work-buffer)
    (message "Batch stopped")))

;;;###autoload
(defun tlon-batch-abstract-show-log ()
  "Pop to the batch log buffer."
  (interactive)
  (pop-to-buffer (get-buffer-create tlon-batch-abstract--log-buffer-name)))

(defun tlon-batch-abstract--log (fmt &rest args)
  "Append a timestamped line to the batch log buffer.
FMT and ARGS are passed to `format'."
  (let ((line (concat (format-time-string "[%H:%M:%S] ")
		      (apply #'format fmt args)
		      "\n"))
	(buf (get-buffer-create tlon-batch-abstract--log-buffer-name)))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
	(save-excursion
	  (goto-char (point-max))
	  (insert line))))))

(defun tlon-batch-abstract--work-buffer ()
  "Return the hidden work buffer, creating it from the bib file if needed."
  (let ((buf (get-buffer tlon-batch-abstract--work-buffer-name)))
    (unless (and buf (buffer-live-p buf))
      (setq buf (generate-new-buffer tlon-batch-abstract--work-buffer-name))
      (with-current-buffer buf
	(shut-up
	  (insert-file-contents tlon-batch-abstract--bib-file)
	  (delay-mode-hooks (bibtex-mode)))
	(set-buffer-modified-p nil)))
    buf))

(defun tlon-batch-abstract--save-work-buffer ()
  "Write the work buffer to disk if it has unsaved modifications.
Does not visit the file, so the user's own buffer visiting the same file
is unaffected."
  (let ((buf (get-buffer tlon-batch-abstract--work-buffer-name)))
    (when (and (buffer-live-p buf)
	       (buffer-modified-p buf))
      (with-current-buffer buf
	(let ((coding-system-for-write 'utf-8))
	  (write-region (point-min) (point-max)
			tlon-batch-abstract--bib-file nil 'silent))
	(set-buffer-modified-p nil)))))

(defun tlon-batch-abstract--kill-work-buffer ()
  "Kill the hidden work buffer, if any."
  (let ((buf (get-buffer tlon-batch-abstract--work-buffer-name)))
    (when (buffer-live-p buf) (kill-buffer buf))))

(defun tlon-batch-abstract--sync-user-buffer ()
  "If the user has the bib file open and unmodified, quietly revert it.
If it is modified, leave it alone and log a warning."
  (let ((buf (get-file-buffer tlon-batch-abstract--bib-file)))
    (when (buffer-live-p buf)
      (if (buffer-modified-p buf)
	  (tlon-batch-abstract--log
	   "Warning: %s has unsaved edits; not reverting"
	   (buffer-name buf))
	(with-current-buffer buf
	  (let ((inhibit-message t))
	    (revert-buffer t t t)))))))

(defun tlon-batch-abstract--check-user-buffer ()
  "Signal an error if the user's bib buffer has unsaved changes."
  (let ((buf (get-file-buffer tlon-batch-abstract--bib-file)))
    (when (and buf (buffer-modified-p buf))
      (user-error "Buffer %s has unsaved changes; save or revert it before running batch"
		  (buffer-name buf)))))

(defun tlon-batch-abstract--resume-from-progress (progress)
  "Resume AI processing from PROGRESS plist."
  (let* ((saved-file (plist-get progress :bib-file))
	 (valid-queue (tlon-batch-abstract--filter-completed-keys-in-file
		       (plist-get progress :queue) saved-file)))
    (setq tlon-batch-abstract--bib-file saved-file
	  tlon-batch-abstract--strategy 'ai
	  tlon-batch-abstract--queue valid-queue
	  tlon-batch-abstract--total (+ (plist-get progress :done)
					(length valid-queue))
	  tlon-batch-abstract--ai-done (plist-get progress :done)
	  tlon-batch-abstract--counters
	  (list :non-ai-set 0 :non-ai-fail 0 :ai-queued 0))
    (tlon-batch-abstract--check-user-buffer)
    (tlon-batch-abstract--work-buffer)
    (tlon-batch-abstract--setup)
    (tlon-batch-abstract--log
     "Resuming: %d entries remaining (%d already done, %d now complete)"
     (length valid-queue) tlon-batch-abstract--ai-done
     (- (length (plist-get progress :queue)) (length valid-queue)))
    (if (null valid-queue)
	(tlon-batch-abstract--finish)
      (tlon-batch-abstract--process-ai-queue))
    (message "Batch resumed in background; see %s for progress"
	     tlon-batch-abstract--log-buffer-name)))

(defun tlon-batch-abstract--filter-completed-keys-in-file (keys file)
  "Return the subset of KEYS in FILE that still lack an abstract."
  (with-temp-buffer
    (insert-file-contents file)
    (delay-mode-hooks (bibtex-mode))
    (cl-remove-if
     (lambda (key)
       (save-excursion
	 (goto-char (point-min))
	 (and (bibtex-search-entry key)
	      (ignore-errors (bibtex-extras-get-field "abstract")))))
     keys)))

(defun tlon-batch-abstract--non-ai-prepare ()
  "Scan the work buffer and queue all entries lacking an abstract.
If `tlon-batch-abstract--start-key' is non-nil, entries before it in
buffer order are skipped entirely, even if they would otherwise qualify.
The start key is honored even when the entry itself already has an
abstract and wouldn't have been queued."
  (setq tlon-batch-abstract--non-ai-queue
	(tlon-batch-abstract--collect-keys-from-start
	 (lambda () (not (ignore-errors (bibtex-extras-get-field "abstract"))))))
  (setq tlon-batch-abstract--non-ai-total
	(length tlon-batch-abstract--non-ai-queue))
  (tlon-batch-abstract--log
   "Non-AI pass: %d entries need abstracts%s"
   tlon-batch-abstract--non-ai-total
   (if tlon-batch-abstract--start-key
       (format " (starting from %s)" tlon-batch-abstract--start-key)
     "")))

(defun tlon-batch-abstract--collect-keys-from-start (filter-fn)
  "Walk the work buffer and return keys satisfying FILTER-FN.
FILTER-FN is called with no arguments at each entry's position and
should return non-nil to include that entry's key in the result.
If `tlon-batch-abstract--start-key' is non-nil, keys before that key
in buffer order are excluded."
  (with-current-buffer (tlon-batch-abstract--work-buffer)
    (let ((queue nil)
	  (started (not tlon-batch-abstract--start-key)))
      (save-excursion
	(goto-char (point-min))
	(bibtex-map-entries
	 (lambda (key _beg _end)
	   (unless started
	     (when (string= key tlon-batch-abstract--start-key)
	       (setq started t)))
	   (when (and started (funcall filter-fn))
	     (push key queue)))))
      (nreverse queue))))

(defun tlon-batch-abstract--non-ai-step (continuation)
  "Look up one non-AI entry, then schedule the next after its answer.
CONTINUATION is called with no arguments when the queue is empty."
  (cond
   ((not tlon-batch-abstract--active-p) nil)
   ((null tlon-batch-abstract--non-ai-queue)
    (tlon-batch-abstract--save-work-buffer)
    (tlon-batch-abstract--sync-user-buffer)
    (tlon-batch-abstract--log
     "Non-AI pass complete: %d set, %d no-match (%d queued for AI)"
     (plist-get tlon-batch-abstract--counters :non-ai-set)
     (plist-get tlon-batch-abstract--counters :non-ai-fail)
     (plist-get tlon-batch-abstract--counters :ai-queued))
    (funcall continuation))
   (t
    (let* ((key (pop tlon-batch-abstract--non-ai-queue))
	   (num (- tlon-batch-abstract--non-ai-total
		   (length tlon-batch-abstract--non-ai-queue)))
	   (advance (tlon-batch-abstract--make-step-advance
		     #'tlon-batch-abstract--non-ai-step continuation)))
      (condition-case err
	  (tlon-batch-abstract--non-ai-process-key key num advance)
	(error
	 (tlon-batch-abstract--log
	  "[non-AI %d/%d] Error for %s: %S"
	  num tlon-batch-abstract--non-ai-total key err)
	 (funcall advance)))))))

(defun tlon-batch-abstract--non-ai-process-key (key num advance)
  "Look up KEY (entry NUM) in the background, record the answer, then ADVANCE.
An answer that arrives after the batch was stopped or restarted is
ignored, and ADVANCE is then not called."
  (let ((ids (tlon-batch-abstract--entry-ids key)))
    (if (not ids)
	(progn
	  (tlon-batch-abstract--log
	   "[non-AI %d/%d] Key not found: %s"
	   num tlon-batch-abstract--non-ai-total key)
	  (funcall advance))
      (tlon-batch-abstract--fetch
       ids
       (lambda (value error)
	 (condition-case err
	     (tlon-batch-abstract--non-ai-record key num value error)
	   (error
	    (tlon-batch-abstract--log
	     "[non-AI %d/%d] Error for %s: %S"
	     num tlon-batch-abstract--non-ai-total key err)))
	 (funcall advance))))))

(defun tlon-batch-abstract--entry-ids (key)
  "Return the DOI, ISBN and URL of KEY in the work buffer as a list.
Return nil if KEY is no longer in the work buffer."
  (tlon-batch-abstract--call-at-entry
   key (lambda ()
	 (mapcar (lambda (field)
		   (ignore-errors (bibtex-extras-get-field field)))
		 '("doi" "isbn" "url")))))

(defun tlon-batch-abstract--call-at-entry (key function)
  "Call FUNCTION with point at KEY's entry in the work buffer.
Return its value, or nil without calling it if KEY is not there."
  (with-current-buffer (tlon-batch-abstract--work-buffer)
    (save-excursion
      (goto-char (point-min))
      (when (bibtex-search-entry key)
	(funcall function)))))

(defun tlon-batch-abstract--fetch (ids callback)
  "Look up an abstract for IDS, a list of DOI, ISBN and URL, in the background.
Call CALLBACK with the abstract and error that
`tlon-bib-fetch-abstract-async' reports, but only if the batch that
started the lookup is still running."
  (let ((generation tlon-batch-abstract--generation))
    (tlon-bib-fetch-abstract-async
     (nth 0 ids) (nth 1 ids) (nth 2 ids)
     (lambda (value error)
       (when (tlon-batch-abstract--current-p generation)
	 (funcall callback value error))))))

(defun tlon-batch-abstract--current-p (generation)
  "Return non-nil if a batch is running and GENERATION is still current."
  (and tlon-batch-abstract--active-p
       (= generation tlon-batch-abstract--generation)))

(defun tlon-batch-abstract--non-ai-record (key num value error)
  "Record the non-AI answer for KEY (entry NUM) and log the outcome.
VALUE is the abstract found, or nil.  ERROR is the failure reported when
no abstract was found, or nil."
  (cond
   (value
    (tlon-batch-abstract--set-abstract-in-work-buffer
     key (tlon-abstract-cleanup value))
    (cl-incf (cl-getf tlon-batch-abstract--counters :non-ai-set))
    (tlon-batch-abstract--log
     "[non-AI %d/%d] Set %s" num tlon-batch-abstract--non-ai-total key))
   ((and (eq tlon-batch-abstract--strategy 'both)
	 (tlon-batch-abstract--call-at-entry
	  key (lambda () (ignore-errors (ebib-extras-get-text-file)))))
    (push key tlon-batch-abstract--queue)
    (cl-incf (cl-getf tlon-batch-abstract--counters :ai-queued))
    (tlon-batch-abstract--log
     "[non-AI %d/%d] Queue for AI: %s"
     num tlon-batch-abstract--non-ai-total key))
   (t
    (cl-incf (cl-getf tlon-batch-abstract--counters :non-ai-fail))
    (tlon-batch-abstract--log
     "[non-AI %d/%d] No match: %s%s"
     num tlon-batch-abstract--non-ai-total key
     (if error (format " (lookup failed: %s)" (car error)) "")))))

(defun tlon-batch-abstract--finish-non-ai-only ()
  "Finish after a non-AI-only strategy completes."
  (tlon-batch-abstract--log "Batch complete (non-AI only)")
  (tlon-batch-abstract--cleanup)
  (tlon-batch-abstract--kill-work-buffer)
  (message "Batch complete (non-AI only); see %s"
	   tlon-batch-abstract--log-buffer-name))

(defun tlon-batch-abstract--both-step (continuation)
  "Process one entry for the interleaved non-AI + AI strategy.
For each entry we try non-AI sources in the background.  If they find
nothing and the entry has a linked text file, fire an AI request whose
callback advances to the next entry.  Otherwise, advance via a short timer.
CONTINUATION is called with no arguments once the queue is empty."
  (cond
   ((not tlon-batch-abstract--active-p) nil)
   ((null tlon-batch-abstract--non-ai-queue)
    (tlon-batch-abstract--save-work-buffer)
    (tlon-batch-abstract--sync-user-buffer)
    (funcall continuation))
   (t
    (let* ((key (pop tlon-batch-abstract--non-ai-queue))
	   (num (- tlon-batch-abstract--non-ai-total
		   (length tlon-batch-abstract--non-ai-queue))))
      (tlon-batch-abstract--both-process-key key num continuation)))))

(defun tlon-batch-abstract--both-process-key (key num continuation)
  "Handle KEY (entry NUM) in the interleaved strategy.
CONTINUATION is passed on to the next `tlon-batch-abstract--both-step'
after this entry finishes, from the callback of its non-AI lookup or of
its AI request.  An answer that arrives after the batch was stopped or
restarted is ignored."
  (let ((advance (tlon-batch-abstract--make-advance continuation)))
    (condition-case err
	(if-let ((ids (tlon-batch-abstract--entry-ids key)))
	    (tlon-batch-abstract--fetch
	     ids
	     (lambda (value _error)
	       (condition-case err
		   (tlon-batch-abstract--both-handle-lookup key num value advance)
		 (error
		  (tlon-batch-abstract--log
		   "[%d/%d] Error for %s: %S"
		   num tlon-batch-abstract--non-ai-total key err)
		  (funcall advance)))))
	  (tlon-batch-abstract--log
	   "[%d/%d] Key not found: %s"
	   num tlon-batch-abstract--non-ai-total key)
	  (funcall advance))
      (error
       (tlon-batch-abstract--log
	"[%d/%d] Error for %s: %S"
	num tlon-batch-abstract--non-ai-total key err)
       (funcall advance)))))

(defun tlon-batch-abstract--make-advance (continuation)
  "Return a function that saves and schedules the next both-step.
CONTINUATION is forwarded to `tlon-batch-abstract--both-step'."
  (tlon-batch-abstract--make-step-advance #'tlon-batch-abstract--both-step
					  continuation))

(defun tlon-batch-abstract--make-step-advance (step continuation)
  "Return a function that saves and schedules STEP with CONTINUATION.
The function takes no arguments and acts only the first time it is called."
  (let ((called nil))
    (lambda ()
      (unless called
	(setq called t)
	(tlon-batch-abstract--save-work-buffer)
	(run-with-timer 0.2 nil step continuation)))))

(defun tlon-batch-abstract--both-handle-lookup (key num value advance)
  "Set VALUE as KEY's abstract or fall back to AI, then ADVANCE.
VALUE is the abstract the non-AI sources found, or nil; a failed source
counts as finding nothing, so that the AI fallback still runs.  NUM is the
1-based position for log messages."
  (if value
      (progn
	(tlon-batch-abstract--set-abstract-in-work-buffer
	 key (tlon-abstract-cleanup value))
	(cl-incf (cl-getf tlon-batch-abstract--counters :non-ai-set))
	(tlon-batch-abstract--log
	 "[%d/%d] Set (non-AI) %s"
	 num tlon-batch-abstract--non-ai-total key)
	(funcall advance))
    (let ((text-file (tlon-batch-abstract--call-at-entry
		      key (lambda () (ignore-errors (ebib-extras-get-text-file))))))
      (if (and text-file
	       (not (tlon-batch-abstract--file-too-large-p text-file)))
	  (tlon-batch-abstract--call-at-entry
	   key (lambda ()
		 (tlon-batch-abstract--both-fire-ai key num text-file advance)))
	(cl-incf (cl-getf tlon-batch-abstract--counters :non-ai-fail))
	(tlon-batch-abstract--log
	 "[%d/%d] No match: %s"
	 num tlon-batch-abstract--non-ai-total key)
	(funcall advance)))))

(defun tlon-batch-abstract--both-fire-ai (key num text-file advance)
  "Fire an async AI request for KEY using TEXT-FILE; ADVANCE on callback.
NUM is the 1-based position for log messages.  A watchdog timer is
started so a stalled gptel request advances automatically after
`tlon-batch-abstract-watchdog-timeout' seconds."
  (let* ((language (or (ignore-errors (bibtex-extras-get-field "langid"))
		       "english"))
	 (lang-code (tlon-get-language-code-from-name language))
	 (prompt (when lang-code
		   (tlon-lookup tlon-ai-get-abstract-prompts
				:prompt :language lang-code))))
    (cond
     ((not prompt)
      (tlon-batch-abstract--log
       "[%d/%d] Skip %s (no prompt for %s)"
       num tlon-batch-abstract--non-ai-total key (or lang-code "?"))
      (funcall advance))
     (t
      (let ((string (ignore-errors (tlon-get-file-as-string text-file))))
	(if (not string)
	    (progn
	      (tlon-batch-abstract--log
	       "[%d/%d] Could not read %s for %s"
	       num tlon-batch-abstract--non-ai-total text-file key)
	      (funcall advance))
	  (tlon-batch-abstract--log
	   "[%d/%d] AI request: %s"
	   num tlon-batch-abstract--non-ai-total key)
	  (let ((gen tlon-batch-abstract--generation))
	    (setq tlon-batch-abstract--pending-advance advance)
	    (tlon-batch-abstract--both-watchdog-start)
	    (tlon-make-gptel-request
	     prompt string
	     (tlon-batch-abstract--both-make-callback key num gen advance)
	     tlon-ai-summarization-model))))))))

(defun tlon-batch-abstract--both-watchdog-start ()
  "Start the watchdog for the in-flight AI request in the `both' pipeline."
  (tlon-batch-abstract--watchdog-stop)
  (setq tlon-batch-abstract--watchdog-timer
	(run-with-timer tlon-batch-abstract-watchdog-timeout nil
			#'tlon-batch-abstract--both-watchdog-fired)))

(defun tlon-batch-abstract--both-watchdog-fired ()
  "Handle a watchdog timeout in the `both' pipeline.
Invalidate the in-flight callback via the generation counter and advance
to the next entry using the pending advance closure."
  (setq tlon-batch-abstract--watchdog-timer nil)
  (cl-incf tlon-batch-abstract--generation)
  (tlon-batch-abstract--log
   "Watchdog fired (gen %d), advancing"
   tlon-batch-abstract--generation)
  (when-let ((advance tlon-batch-abstract--pending-advance))
    (setq tlon-batch-abstract--pending-advance nil)
    (when tlon-batch-abstract--active-p
      (funcall advance))))

(defun tlon-batch-abstract--both-make-callback (key num gen advance)
  "Return an AI callback for KEY (entry NUM) that advances via ADVANCE.
GEN is the generation counter at the time the request was issued; if
the counter has since advanced (watchdog fired) or the batch has been
stopped (`tlon-batch-abstract--active-p' is nil), the callback is a
no-op to avoid writing to a killed work buffer or advancing twice."
  (lambda (response info)
    (cond
     ((not tlon-batch-abstract--active-p) nil)
     ((/= gen tlon-batch-abstract--generation)
      (tlon-batch-abstract--log
       "[%d/%d] Stale callback for %s (gen %d, now %d)"
       num tlon-batch-abstract--non-ai-total key gen
       tlon-batch-abstract--generation))
     (t
      (tlon-batch-abstract--watchdog-stop)
      (setq tlon-batch-abstract--pending-advance nil)
      (condition-case err
	  (cond
	   (response
	    (tlon-batch-abstract--set-abstract-in-work-buffer key response)
	    (cl-incf tlon-batch-abstract--ai-done)
	    (tlon-batch-abstract--log
	     "[%d/%d] Set (AI) %s"
	     num tlon-batch-abstract--non-ai-total key))
	   (t
	    (tlon-batch-abstract--log
	     "[%d/%d] AI failed for %s (status: %s)"
	     num tlon-batch-abstract--non-ai-total key
	     (or (plist-get info :http-status) "unknown"))))
	(error
	 (tlon-batch-abstract--log
	  "[%d/%d] AI callback error for %s: %S"
	  num tlon-batch-abstract--non-ai-total key err)))
      (funcall advance)))))

(defun tlon-batch-abstract--finish-both ()
  "Finalize the interleaved strategy after all entries are processed."
  (tlon-batch-abstract--save-work-buffer)
  (tlon-batch-abstract--sync-user-buffer)
  (tlon-batch-abstract--progress-delete)
  (tlon-batch-abstract--log
   "Batch complete: %d non-AI, %d AI, %d skipped (of %d)"
   (plist-get tlon-batch-abstract--counters :non-ai-set)
   tlon-batch-abstract--ai-done
   (plist-get tlon-batch-abstract--counters :non-ai-fail)
   tlon-batch-abstract--non-ai-total)
  (tlon-batch-abstract--cleanup)
  (tlon-batch-abstract--kill-work-buffer)
  (message "Batch complete; see %s"
	   tlon-batch-abstract--log-buffer-name))

(defun tlon-batch-abstract--start-ai-pass ()
  "Start the AI pass after the non-AI pass finishes."
  (setq tlon-batch-abstract--queue (nreverse tlon-batch-abstract--queue)
	tlon-batch-abstract--total (length tlon-batch-abstract--queue))
  (tlon-batch-abstract--progress-save)
  (if (zerop tlon-batch-abstract--total)
      (tlon-batch-abstract--finish)
    (tlon-batch-abstract--log "Starting AI pass: %d entries"
			      tlon-batch-abstract--total)
    (tlon-batch-abstract--process-ai-queue)))

(defun tlon-batch-abstract--ai-collect-from-work-buffer ()
  "Queue entries lacking an abstract that have a linked text file.
If `tlon-batch-abstract--start-key' is non-nil, entries before it in
buffer order are skipped."
  (setq tlon-batch-abstract--queue
	(tlon-batch-abstract--collect-keys-from-start
	 (lambda ()
	   (and (not (ignore-errors (bibtex-extras-get-field "abstract")))
		(ignore-errors (ebib-extras-get-text-file)))))))

(defun tlon-batch-abstract--process-ai-queue ()
  "Process the next entry in the AI abstract queue."
  (when tlon-batch-abstract--active-p
    (tlon-batch-abstract--process-next-entry)))

(defun tlon-batch-abstract--process-next-entry ()
  "Pop the next key and fire an AI request for it."
  (if (and (null tlon-batch-abstract--retry-key)
	   (null tlon-batch-abstract--queue))
      (tlon-batch-abstract--finish)
    (let* ((key (or tlon-batch-abstract--retry-key
		    (pop tlon-batch-abstract--queue)))
	   (num (- tlon-batch-abstract--total
		   (length tlon-batch-abstract--queue)))
	   (gen tlon-batch-abstract--generation))
      (setq tlon-batch-abstract--retry-key nil)
      (tlon-batch-abstract--progress-save)
      (condition-case err
	  (tlon-batch-abstract--request-for-key key num gen)
	(error
	 (tlon-batch-abstract--log
	  "[AI %d/%d] Error for %s: %S"
	  num tlon-batch-abstract--total key err)
	 (tlon-batch-abstract--schedule-next))))))

(defun tlon-batch-abstract--finish ()
  "Finalize a completed batch run."
  (tlon-batch-abstract--save-work-buffer)
  (tlon-batch-abstract--sync-user-buffer)
  (tlon-batch-abstract--progress-delete)
  (tlon-batch-abstract--log
   "Batch complete: %d AI abstracts set" tlon-batch-abstract--ai-done)
  (tlon-batch-abstract--cleanup)
  (tlon-batch-abstract--kill-work-buffer)
  (message "Batch complete; see %s"
	   tlon-batch-abstract--log-buffer-name))

(defun tlon-batch-abstract--request-for-key (key num gen)
  "Fire an AI abstract request for KEY (entry NUM, generation GEN)."
  (with-current-buffer (tlon-batch-abstract--work-buffer)
    (save-excursion
      (goto-char (point-min))
      (if (not (bibtex-search-entry key))
	  (progn
	    (tlon-batch-abstract--log
	     "[AI %d/%d] Key not found: %s"
	     num tlon-batch-abstract--total key)
	    (tlon-batch-abstract--schedule-next))
	(tlon-batch-abstract--dispatch-at-point key num gen)))))

(defun tlon-batch-abstract--dispatch-at-point (key num gen)
  "With point on KEY's entry, dispatch the AI request.
NUM is the entry number and GEN the generation counter."
  (let* ((file (ignore-errors (ebib-extras-get-text-file)))
	 (language (or (ignore-errors (bibtex-extras-get-field "langid"))
		       "english"))
	 (lang-code (tlon-get-language-code-from-name language))
	 (prompt (when lang-code
		   (tlon-lookup tlon-ai-get-abstract-prompts
				:prompt :language lang-code))))
    (tlon-batch-abstract--dispatch-request
     key num gen file prompt lang-code)))

(defun tlon-batch-abstract--dispatch-request (key num gen file prompt lang-code)
  "Dispatch the gptel request for KEY or skip if prerequisites are missing.
NUM is the entry number, GEN the generation counter, FILE the text file,
PROMPT the AI prompt, and LANG-CODE the language code."
  (cond
   ((not (and file prompt))
    (tlon-batch-abstract--log
     "[AI %d/%d] Skip %s (no prompt for %s)"
     num tlon-batch-abstract--total key (or lang-code "?"))
    (tlon-batch-abstract--schedule-next))
   ((tlon-batch-abstract--file-too-large-p file)
    (tlon-batch-abstract--log
     "[AI %d/%d] Skip %s (file too large: %s)"
     num tlon-batch-abstract--total key
     (file-size-human-readable (file-attribute-size (file-attributes file))))
    (tlon-batch-abstract--schedule-next))
   (t
    (tlon-batch-abstract--send-request key num gen file prompt))))

(defun tlon-batch-abstract--file-too-large-p (file)
  "Return non-nil if FILE is over `tlon-batch-abstract-max-file-bytes'."
  (and (> tlon-batch-abstract-max-file-bytes 0)
       (file-exists-p file)
       (> (file-attribute-size (file-attributes file))
	  tlon-batch-abstract-max-file-bytes)))

(defun tlon-batch-abstract--send-request (key num gen file prompt)
  "Read FILE, fire the gptel request for KEY (entry NUM, generation GEN).
PROMPT is the summarization prompt."
  (let ((string (ignore-errors (tlon-get-file-as-string file))))
    (if (not string)
	(progn
	  (tlon-batch-abstract--log
	   "[AI %d/%d] Could not read file for %s"
	   num tlon-batch-abstract--total key)
	  (tlon-batch-abstract--schedule-next))
      (tlon-batch-abstract--log
       "[AI %d/%d] %s (gen %d)..." num tlon-batch-abstract--total key gen)
      (tlon-batch-abstract--watchdog-start)
      (tlon-make-gptel-request
       prompt string
       (tlon-batch-abstract--make-callback key num gen)
       tlon-ai-summarization-model))))

(defun tlon-batch-abstract--make-callback (key num gen)
  "Return a callback for the AI abstract request for KEY (entry NUM).
GEN is the generation counter at the time the request was issued."
  (lambda (response info)
    (tlon-batch-abstract--watchdog-stop)
    (if (/= gen tlon-batch-abstract--generation)
	(tlon-batch-abstract--log
	 "[AI %d/%d] Stale callback for %s (gen %d, now %d)"
	 num tlon-batch-abstract--total key gen
	 tlon-batch-abstract--generation)
      (tlon-batch-abstract--handle-response key num response info)
      (tlon-batch-abstract--schedule-next))))

(defun tlon-batch-abstract--handle-response (key num response info)
  "Handle the AI RESPONSE for KEY (entry NUM) with request INFO."
  (let ((http-status (plist-get info :http-status)))
    (cond
     (response
      (tlon-batch-abstract--handle-success key num response))
     ((tlon-batch-abstract--retryable-status-p http-status)
      (tlon-batch-abstract--handle-retry key num http-status))
     (t
      (tlon-batch-abstract--handle-failure key num http-status info)))))

(defun tlon-batch-abstract--handle-success (key num response)
  "Set the abstract from RESPONSE for KEY (entry NUM) and reset error state."
  (condition-case err
      (progn
	(tlon-batch-abstract--set-abstract-in-work-buffer key response)
	(tlon-batch-abstract--save-work-buffer)
	(cl-incf tlon-batch-abstract--ai-done)
	(setq tlon-batch-abstract--consecutive-errors 0
	      tlon-batch-abstract--backoff-delay 1)
	(tlon-batch-abstract--log
	 "[AI %d/%d] Set %s" num tlon-batch-abstract--total key))
    (error
     (tlon-batch-abstract--log
      "[AI %d/%d] Callback error for %s: %S"
      num tlon-batch-abstract--total key err))))

(defun tlon-batch-abstract--set-abstract-in-work-buffer (key response)
  "Write RESPONSE to the `abstract' field of KEY in the work buffer."
  (with-current-buffer (tlon-batch-abstract--work-buffer)
    (save-excursion
      (goto-char (point-min))
      (unless (bibtex-search-entry key)
	(error "Could not find entry for key %s in work buffer" key))
      (shut-up (bibtex-set-field "abstract" response)))))

(defun tlon-batch-abstract--handle-retry (key num http-status)
  "Schedule KEY (entry NUM) for retry after HTTP-STATUS error."
  (tlon-batch-abstract--log
   "[AI %d/%d] Retryable (%s) for %s, retry after %ds"
   num tlon-batch-abstract--total http-status key
   tlon-batch-abstract--backoff-delay)
  (setq tlon-batch-abstract--retry-key key)
  (cl-incf tlon-batch-abstract--consecutive-errors)
  (setq tlon-batch-abstract--backoff-delay
	(min (* tlon-batch-abstract--backoff-delay 2)
	     tlon-batch-abstract-max-backoff)))

(defun tlon-batch-abstract--handle-failure (key num http-status info)
  "Log non-retryable failure for KEY (entry NUM).
HTTP-STATUS and INFO provide error details."
  (tlon-batch-abstract--log
   "[AI %d/%d] Failed for %s (status: %s, error: %S)"
   num tlon-batch-abstract--total key
   (or http-status "unknown")
   (plist-get info :error))
  (cl-incf tlon-batch-abstract--consecutive-errors))

(defun tlon-batch-abstract--retryable-status-p (http-status)
  "Return non-nil if HTTP-STATUS indicates a retryable error."
  (and http-status
       (or (string= http-status "429")
	   (string-match-p "^5" http-status))))

(defun tlon-batch-abstract--setup ()
  "Initialize batch infrastructure: curl args, generation, active flag.
Neutralizes `tlon-ai-batch-fun' so that callbacks of the legacy
per-entry iteration path (`tlon-ai-batch-continue') cannot restart
themselves while the background driver runs."
  (cl-incf tlon-batch-abstract--generation)
  (setq tlon-batch-abstract--active-p t
	tlon-batch-abstract--consecutive-errors 0
	tlon-batch-abstract--backoff-delay 1
	tlon-batch-abstract--retry-key nil)
  (setq tlon-batch-abstract--saved-batch-fun (list tlon-ai-batch-fun))
  (setq tlon-ai-batch-fun nil)
  (when (> tlon-batch-abstract-curl-max-time 0)
    (setq tlon-batch-abstract--saved-curl-args (list gptel-curl-extra-args))
    (setq gptel-curl-extra-args
	  (append gptel-curl-extra-args
		  (list "--max-time"
			(number-to-string
			 tlon-batch-abstract-curl-max-time))))))

(defun tlon-batch-abstract--cleanup ()
  "Restore global state after a batch run completes or is aborted."
  (tlon-batch-abstract--watchdog-stop)
  (when tlon-batch-abstract--saved-curl-args
    (setq gptel-curl-extra-args (car tlon-batch-abstract--saved-curl-args))
    (setq tlon-batch-abstract--saved-curl-args nil))
  (when tlon-batch-abstract--saved-batch-fun
    (setq tlon-ai-batch-fun (car tlon-batch-abstract--saved-batch-fun))
    (setq tlon-batch-abstract--saved-batch-fun nil))
  (setq tlon-batch-abstract--active-p nil
	tlon-batch-abstract--consecutive-errors 0
	tlon-batch-abstract--backoff-delay 1
	tlon-batch-abstract--retry-key nil
	tlon-batch-abstract--strategy nil
	tlon-batch-abstract--non-ai-queue nil
	tlon-batch-abstract--start-key nil
	tlon-batch-abstract--pending-advance nil))

(defun tlon-batch-abstract--schedule-next ()
  "Schedule the next queue entry with backoff and circuit-breaker logic."
  (let ((delay tlon-batch-abstract--backoff-delay))
    (when (>= tlon-batch-abstract--consecutive-errors
	      tlon-batch-abstract-circuit-breaker-threshold)
      (setq delay tlon-batch-abstract-circuit-breaker-pause
	    tlon-batch-abstract--consecutive-errors 0
	    tlon-batch-abstract--backoff-delay 1)
      (tlon-batch-abstract--log
       "Circuit breaker tripped, pausing %ds" delay))
    (run-with-timer delay nil #'tlon-batch-abstract--process-ai-queue)))

(defun tlon-batch-abstract--watchdog-start ()
  "Start the watchdog timer for the current AI request."
  (tlon-batch-abstract--watchdog-stop)
  (setq tlon-batch-abstract--watchdog-timer
	(run-with-timer tlon-batch-abstract-watchdog-timeout nil
			#'tlon-batch-abstract--watchdog-fired)))

(defun tlon-batch-abstract--watchdog-stop ()
  "Cancel the current watchdog timer, if any."
  (when tlon-batch-abstract--watchdog-timer
    (cancel-timer tlon-batch-abstract--watchdog-timer)
    (setq tlon-batch-abstract--watchdog-timer nil)))

(defun tlon-batch-abstract--watchdog-fired ()
  "Handle a watchdog timeout: invalidate the stale callback and advance."
  (setq tlon-batch-abstract--watchdog-timer nil)
  (cl-incf tlon-batch-abstract--generation)
  (cl-incf tlon-batch-abstract--consecutive-errors)
  (tlon-batch-abstract--log
   "Watchdog fired (gen %d), advancing" tlon-batch-abstract--generation)
  (tlon-batch-abstract--schedule-next))

(defun tlon-batch-abstract--progress-save ()
  "Persist the current queue and metadata to the progress file."
  (with-temp-file tlon-batch-abstract-progress-file
    (insert ";;; tlon-batch-abstract progress -*- no-byte-compile: t -*-\n\n")
    (prin1 (list :bib-file tlon-batch-abstract--bib-file
		 :queue tlon-batch-abstract--queue
		 :total tlon-batch-abstract--total
		 :done tlon-batch-abstract--ai-done
		 :timestamp (float-time))
	   (current-buffer))
    (insert "\n")))

(defun tlon-batch-abstract--progress-load ()
  "Load progress from the progress file, or return nil if absent."
  (let ((file tlon-batch-abstract-progress-file))
    (when (file-exists-p file)
      (with-temp-buffer
	(insert-file-contents file)
	(goto-char (point-min))
	(while (looking-at "^;")
	  (forward-line 1))
	(condition-case nil
	    (read (current-buffer))
	  (error nil))))))

(defun tlon-batch-abstract--progress-delete ()
  "Delete the progress file if it exists."
  (when (file-exists-p tlon-batch-abstract-progress-file)
    (delete-file tlon-batch-abstract-progress-file)))

;;;;; Move entries

;;;###autoload
(defun tlon-move-entry-to-fluid (&optional key)
  "Move entry with KEY to FILE.
Save citekey to \"kill-ring\". If KEY is nil, use the key of the entry at point."
  (interactive)
  ;; TODO: add ensure in tex modes check
  (let ((key (or key (tlon-get-key-at-point))))
    (bibtex-extras-move-entry key tlon-file-fluid)
    (tlon-add-or-update-tlon-field-in-file key tlon-file-fluid)
    (kill-new key)
    (message "Moved entry `%1$s' to `%s' and copied `%1$s' to kill ring." key tlon-file-fluid)))

;;;###autoload
(defun tlon-move-all-fluid-entries-to-stable ()
  "Move all entries in `fluid.bib' to `stable.bib'."
  (interactive)
  (when (or (buffer-modified-p (find-file-noselect tlon-file-fluid))
	    (buffer-modified-p (find-file-noselect tlon-file-stable)))
    (user-error "Save `fluid.bib' and `stable.bib' before proceeding"))
  (let (entries)
    (with-current-buffer (find-file-noselect tlon-file-fluid)
      (widen)
      (setq entries (buffer-string)))
    (with-current-buffer (find-file-noselect tlon-file-stable)
      (widen)
      (goto-char (point-max))
      (insert entries)
      (save-buffer))
    (with-current-buffer (find-file-noselect tlon-file-fluid)
      (erase-buffer)
      (save-buffer))
    (message "Moved all entries from `fluid.bib' to `stable.bib'. You may want to commit these changes.")))

;;;;; Add fields

(defun tlon-add-or-update-tlon-field ()
  "Add or update \"database\" field with \"Tlön\" value in the current BibTeX entry."
  (bibtex-extras-add-or-update-field "database" "Tlön"))

(defun tlon-add-or-update-tlon-field-in-file (key file)
  "Add or update \"database\" field with \"Tlön\" value in KEY of FILE."
  (with-current-buffer (find-file-noselect file)
    (widen)
    (bibtex-search-entry key)
    (tlon-add-or-update-tlon-field)
    (save-buffer)))

(defun tlon-add-database-field (file)
  "Iterate over each entry in FILE and add/update the `database' field.
Adds the field `database' to every entry if it doesn't have it
and sets the value of the field for all entries to `Tlön'."
  (interactive "fBibTeX file: ")
  (with-current-buffer (find-file-noselect file)
    (save-excursion
      (bibtex-map-entries
       (lambda (_key start _end)
	 (save-excursion
	   (goto-char start)
	   (tlon-add-or-update-tlon-field)))))
    ;; Save the updated entries to the file
    (save-buffer)))

(defun tlon-auto-add-database-field ()
  "Run `bibtex-extras-add-database-field' every time `new.bib' is saved."
  (let ((file tlon-file-fluid))
    (when (string= (buffer-file-name) file)
      (tlon-add-database-field file))))

;;;;; Modify fields

(declare-function citar-extras-goto-bibtex-entry "citar-extras")
;;;###autoload
(defun tlon-bib-swap-colon-in-title (&optional key)
  "Swap colon and modified letter colon in the title of a BibTeX entry.
Prompt for KEY, jump to the entry using `citar-extras-goto-bibtex-entry',
replace all occurrences of \":\" with \"꞉\" or vice versa in the title field,
save the buffer, and display an appropriate message."
  (interactive)
  (let ((key (citar-extras-goto-bibtex-entry key)))
    (bibtex-narrow-to-entry)
    (let ((bounds (bibtex-search-forward-field "title" t))
	  direction)
      (unless bounds
	(user-error "Entry %s has no title field" key))
      (let* ((title (bibtex-text-in-field-bounds bounds t))
	     (new-title
	      (cond
	       ((string-match-p "꞉" title)
		(setq direction 'modified-to-colon)
		(replace-regexp-in-string "꞉" ":" title nil t))
	       ((string-match-p ":" title)
		(setq direction 'colon-to-modified)
		(replace-regexp-in-string ":" "꞉" title nil t))
	       (t
		(user-error "Title for %s contains neither \":\" nor \"꞉\"" key))))
	     (msg (format (if (eq direction 'colon-to-modified)
			      "Replaced colon with modified letter colon in title of %s"
			    "Replaced modified letter colon with colon in title of %s")
			  key)))
	(bibtex-set-field "title" new-title)
	(save-buffer)
	(kill-buffer)
	(run-with-timer 0.5 nil (lambda () (message msg)))))))

;;;;; Cleanup

(declare-function bibtex-extras-escape-special-characters "bibtex-extras")
;;;###autoload
(defun tlon-auto-clean-entry ()
  "Clean up bibtex entry at point upon saving."
  (when (and (derived-mode-p 'bibtex-mode)
	     (< (point-min) (point-max)))
    (let ((after-save-hook nil))
      (tlon-remove-empty-spaces)
      (bibtex-extras-escape-special-characters)
      (when (and
	     (not (file-equal-p (buffer-file-name) tlon-file-db-upstream))
	     (looking-at bibtex-any-entry-maybe-empty-head))
	(bibtex-clean-entry))
      (save-buffer))))

(defun tlon-add-lang-id-to-entries ()
  "Add `langid' field to entries in the current buffer, if missing."
  (interactive)
  (tlon-ensure-bibtex)
  (widen)
  (while (bibtex-next-entry)
    (bibtex-narrow-to-entry)
    (unless (bibtex-extras-get-field "langid")
      (let ((lang (tlon-select-language)))
	(bibtex-set-field "langid" lang)))
    (widen)))

(defun tlon-remove-empty-spaces ()
  "Remove empty spaces at the end of field."
  (save-excursion
    (goto-char (point-min))
    (while (re-search-forward " \\}" nil t)
      (replace-match "}" t t))))

(defvar bibtex-extras-escaped-characters)
;;;###autoload
(defun tlon-bib-unescape-escaped-characters (&optional file)
  "Unescape characters escaped by `bibtex-extras-escaped-characters' in FILE.
If FILE is nil, use the file visited by the current buffer, if any. Return the
total number of replacements made."
  (interactive)
  (let* ((buf (if file (find-file-noselect file) (current-buffer)))
	 (total 0))
    (unless (buffer-live-p buf)
      (user-error "No file specified and current buffer does not visit a file"))
    (with-current-buffer buf
      (save-excursion
	(save-restriction
	  (widen)
	  (let ((case-fold-search nil))
	    (dolist (ch bibtex-extras-escaped-characters)
	      (let* ((s (if (integerp ch) (char-to-string ch) ch))
		     (from (concat "\\\\" s)))
		(goto-char (point-min))
		(while (search-forward from nil t)
		  (replace-match s nil t)
		  (cl-incf total)))))
	  (save-buffer))))
    (when (called-interactively-p 'interactive)
      (message "Unescaped %d occurrence%s%s"
	       total
	       (if (= total 1) "" "s")
	       (if (and (buffer-live-p buf) (buffer-file-name buf))
		   (format " in %s" (file-name-nondirectory (buffer-file-name buf)))
		 "")))
    total))

(defun tlon-bib-remove-url-fields-with-field (field &optional save)
  "Remove the `url' field from entries that also have FIELD in the current buffer.
If SAVE is non-nil, save the buffer after modification.  Display a message
reporting how many entries were updated."
  (tlon-ensure-bibtex)
  (save-excursion
    (widen)
    (goto-char (point-min))
    (let ((removed 0))
      (bibtex-map-entries
       (lambda (_key start _end)
	 (save-excursion
	   (goto-char start)
	   (save-restriction
	     (bibtex-narrow-to-entry)
	     (when (and (bibtex-extras-get-field field)
			(bibtex-extras-get-field "url"))
	       ;; completely remove the url field instead of only clearing its value
	       (when-let ((url-bounds (bibtex-search-forward-field "url" t)))
		 (goto-char (bibtex-start-of-name-in-field url-bounds))
		 ;; kill the whole field (including trailing comma, if any)
		 (bibtex-kill-field nil t))
	       (cl-incf removed))))))
      (when save (save-buffer))
      (message "Removed url field from %d entr%s."
	       removed (if (= removed 1) "y" "ies")))))

;;;###autoload
(defun tlon-bib-remove-url-fields-with-doi (&optional save)
  "Remove the `url' field from entries with a `doi' field in the current buffer.
If SAVE is non-nil (interactively with a prefix argument), save the buffer after
modification. Display a message reporting how many entries were updated."
  (interactive "P")
  (tlon-bib-remove-url-fields-with-field "doi" save))

;;;###autoload
(defun tlon-bib-remove-url-fields-with-isbn (&optional save)
  "Remove the `url' field from entries with an `isbn' field in the current buffer.
If SAVE is non-nil (interactively with a prefix argument), save the buffer after
modification. Display a message reporting how many entries were updated."
  (interactive "P")
  (tlon-bib-remove-url-fields-with-field "isbn" save))

;;;;; Autokey

(defun tlon-generate-autokey (author year title)
  "Generate a BibTeX key based on AUTHOR, YEAR, and TITLE."
  ;; TODO: check that they key doesn't already exist in all metadata
  (let* ((author (tlon-autokey-get-names author))
	 (year (tlon-autokey-get-year year))
	 (title (tlon-autokey-get-title title))
	 (autokey (concat bibtex-autokey-prefix-string
			  author
			  (unless (or (equal author "")
				      (equal year ""))
			    bibtex-autokey-name-year-separator)
			  year
			  (unless (or (and (equal author "")
					   (equal year ""))
				      (equal title ""))
			    bibtex-autokey-year-title-separator)
			  title)))
    (if bibtex-autokey-before-presentation-function
	(funcall bibtex-autokey-before-presentation-function autokey)
      autokey)))

(defun tlon-autokey-get-names (name)
  "Return formatted contents of NAME field."
  (if (string= "" name)
      name
    (let* ((case-fold-search t)
	   (name-list (mapcar #'bibtex-autokey-demangle-name
			      (split-string name "[ \t\n]+and[ \t\n]+")))
	   additional-name)
      (unless (or (not (numberp bibtex-autokey-names))
		  (<= (length name-list)
		      (+ bibtex-autokey-names
			 bibtex-autokey-names-stretch)))
	(setq name-list (nreverse (nthcdr (- (length name-list)
					     bibtex-autokey-names)
					  (nreverse name-list)))
	      additional-name bibtex-autokey-additional-names))
      (concat (mapconcat #'identity name-list
			 bibtex-autokey-name-separator)
	      additional-name))))

(defun tlon-autokey-get-year (year)
  "Get formatted contents of YEAR field."
  (substring year (max 0 (- (length year) bibtex-autokey-year-length))))

(defun tlon-autokey-get-title (title)
  "Get formatted contents of TITLE field."
  (let ((case-fold-search t))
    (if (string-match bibtex-autokey-title-terminators title)
	(setq title (substring title 0 (match-beginning 0))))
    (let ((counter 0)
	  (ignore-re (concat "\\`\\(?:"
			     (mapconcat #'identity
					bibtex-autokey-titleword-ignore "\\|")
			     "\\)\\'"))
	  titlewords titlewords-extra word)
      (while (and (or (not (numberp bibtex-autokey-titlewords))
		      (< counter (+ bibtex-autokey-titlewords
				    bibtex-autokey-titlewords-stretch)))
		  (string-match "\\b\\w[\\w''ʼ]*" title))
	(setq word (replace-regexp-in-string "[''ʼ]" ""
					     (match-string 0 title))
	      title (substring title (match-end 0)))
	;; `bibtex-autokey-titleword-ignore'.
	(unless (let (case-fold-search)
		  (string-match ignore-re word))
	  (setq counter (1+ counter))
	  (if (or (not (numberp bibtex-autokey-titlewords))
		  (<= counter bibtex-autokey-titlewords))
	      (push word titlewords)
	    (push word titlewords-extra))))
      (unless (string-match "\\b\\w[\\w''ʼ]*" title)
	(setq titlewords (append titlewords-extra titlewords)))
      (mapconcat #'bibtex-autokey-demangle-title (nreverse titlewords)
		 bibtex-autokey-titleword-separator))))

;;;;; Add missing URLs

(defvar zotra-extras-add-multiple-urls-from-file)
(declare-function files-extras-list-to-lines "files-extras")
;;;###autoload
(defun tlon-prompt-to-add-missing-urls ()
  "Prompt to add missing URLs in the current buffer to the Tlön bibliography."
  (interactive)
  (save-excursion
    (let ((urls (tlon-get-missing-urls))
	  urls-to-add urls-to-exclude)
      (dolist (url urls urls-to-add)
	(goto-char (point-min))
	(re-search-forward url nil t)
	(hi-lock-face-buffer (regexp-quote url) 'hi-yellow)
	(if (and (not (member url urls-to-exclude))
		 (y-or-n-p (format "%s is missing from bibliography. Add? " url)))
	    (push url urls-to-add)
	  (push url urls-to-exclude))
	(hi-lock-unface-buffer (regexp-quote url)))
      (if (null urls-to-add)
	  (message "No URLs to add.")
	(files-extras-list-to-lines urls-to-add zotra-extras-add-multiple-urls-from-file)
	(message "Saved URLs to `%s'. You can now add them with Zotra via `zotra-extras-add-multiple-urls'."
		 zotra-extras-add-multiple-urls-from-file)))))

;; TODO: maybe generalize to other fields, e.g. isbn, doi
(declare-function simple-extras-simplify-url "simple-extras")
(declare-function tlon-import-eaf-get-id-from-identifier "tlon-import")
(declare-function tlon-get-urls-in-file "tlon-url")
(defun tlon-get-missing-urls (&optional file)
  "Return all URLs present in FILE but missing in the Tlön bibliography.
If FILE is nil, use the file visited by the current buffer."
  (let* ((file (or file (buffer-file-name)))
	 (urls-in-biblio (tlon-get-field-in-bibliography "url"))
	 (urls-in-file (tlon-get-urls-in-file file))
	 (urls-in-biblio-simple (mapcar #'simple-extras-simplify-url urls-in-biblio))
	 (urls-in-file-simple (mapcar #'simple-extras-simplify-url urls-in-file))
	 (missing-urls-simple (cl-set-difference urls-in-file-simple urls-in-biblio-simple :test #'string=)))
    (mapcar (lambda (url)
	      (concat "https://" url))
	    missing-urls-simple)))

(declare-function simple-extras-slugify "simple-extras")

(defun tlon-bib--get-field-fn ()
  "Return the field-getter function for the current BibTeX-related mode."
  (pcase major-mode
    ('ebib-entry-mode #'ebib-extras-get-field)
    ('bibtex-mode #'bibtex-extras-get-field)
    (_ (user-error "Not in a BibTeX-related mode"))))

(defun tlon-bib--set-field-fn ()
  "Return the field-setter function for the current BibTeX-related mode."
  (pcase major-mode
    ('ebib-entry-mode #'ebib-extras-set-field)
    ('bibtex-mode #'bibtex-set-field)
    (_ (user-error "Not in a BibTeX-related mode"))))

(defun tlon-bib--field-accessors ()
  "Return (GET-FN SET-FN) for the current BibTeX-related mode.
Signal an error if not in a BibTeX-related mode."
  (list (tlon-bib--get-field-fn) (tlon-bib--set-field-fn)))

;;;###autoload
(defun tlon-bib-populate-url-field ()
  "Populate the `url' field of the BibTeX entry at point.
Build the URL as BASE/PATH/SLUG where:
- BASE is (tlon-repo-lookup :url :subproject \"uqbar\" :language LANG)
- PATH is (tlon-lookup tlon-core-bare-dirs LANG \"en\" \"articles\")
- SLUG is (simple-extras-slugify (TITLE))

LANG is the two-letter language code derived from the entry's `langid' field."
  (interactive)
  (tlon-ensure-bib)
  (cl-destructuring-bind (get-field set-field) (tlon-bib--field-accessors)
    (save-restriction
      (when (derived-mode-p 'bibtex-mode)
        (bibtex-narrow-to-entry)
        (bibtex-beginning-of-entry))
      (let* ((lang-name (funcall get-field "langid"))
	     (_ (unless lang-name (user-error "Entry has no langid field")))
	     (lang (tlon-lookup tlon-languages-properties :code :name lang-name))
	     (_ (unless lang (user-error "Could not determine language code for %s" lang-name)))
	     (title (funcall get-field "title"))
	     (_ (unless title (user-error "Entry has no title field")))
	     (slug (simple-extras-slugify (tlon-bib-remove-braces title)))
	     (base (tlon-repo-lookup :url :subproject "uqbar" :language lang))
	     (_ (unless base (user-error "Could not determine base URL for language %s" lang)))
	     (path (tlon-lookup tlon-core-bare-dirs lang "en" "articles"))
	     (_ (unless path (user-error "Could not determine path for language %s" lang)))
	     (url (mapconcat #'identity
			     (list (string-remove-suffix "/" base)
				   (string-trim path "/")
				   slug)
			     "/")))
	(when (funcall get-field "url")
	  (unless (y-or-n-p "Entry already has a url. Overwrite? ")
	    (user-error "Aborted")))
	(funcall set-field "url" url)
	(message "Set url of `%s' to %s." (tlon-get-key-at-point) url)))))

(declare-function tlon-yaml-get-filenames-in-dir "tlon-yaml")
(declare-function tlon-yaml-get-key "tlon-yaml")

(defun tlon-bib--batch-process-keys-in-language (field-label process-key-fn)
  "Process all BibTeX keys in the language of the entry at point.
FIELD-LABEL is used for the summary message (e.g. \"URLs\", \"journaltitle\").
PROCESS-KEY-FN is called with two arguments, KEY and LANG, and should return
one of:
  \\='updated  -- field was set
  \\='skipped  -- field existed and was not overwritten
If PROCESS-KEY-FN signals an error, it is caught and counted as missing."
  (let* ((get-field (car (tlon-bib--field-accessors)))
	 (lang-name (funcall get-field "langid"))
	 (_ (unless lang-name (user-error "Entry has no langid field")))
	 (lang (tlon-lookup tlon-languages-properties :code :name lang-name))
	 (_ (unless lang (user-error "Could not determine language code for %s" lang-name)))
	 (repo-dir (tlon-repo-lookup :dir :subproject "uqbar" :language lang))
	 (_ (unless repo-dir (user-error "Could not determine repository directory for %s" lang)))
	 (path (tlon-lookup tlon-core-bare-dirs lang "en" "articles"))
	 (_ (unless path (user-error "Could not determine path for language %s" lang)))
	 (articles-dir (file-name-concat repo-dir path))
	 (files (let* ((names (tlon-yaml-get-filenames-in-dir articles-dir "md")))
		  (mapcar (lambda (name)
			    (if (file-name-absolute-p name)
				name
			      (file-name-concat articles-dir name)))
			  names)))
	 (keys (delete-dups (delq nil (mapcar (lambda (f) (tlon-yaml-get-key "key" f)) files))))
	 (_ (when (null keys)
	      (user-error "No article keys found in %s" articles-dir)))
	 (updated 0)
	 (skipped 0)
	 (missing 0))
    (dolist (key keys)
      (condition-case err
	  (pcase (funcall process-key-fn key lang)
	    ('updated (cl-incf updated))
	    ('skipped (cl-incf skipped)))
	(error
	 (cl-incf missing)
	 (message "Could not process key %s: %s" key (error-message-string err)))))
    (message "Populate %s (%s): %d updated, %d skipped (had value), %d not found"
	     field-label lang updated skipped missing)))

;;;###autoload
(defun tlon-bib-populate-url-fields-in-language ()
  "Populate the `url' field for all entries in the language at point.
Determine LANG from the current entry's `langid', collect all article files in
the corresponding site directory, read their `key' from YAML front matter, and
for each matching BibTeX entry, populate the `url` field if missing or empty.
If the field is present, prompt to confirm overwriting and regenerate it via
`tlon-bib-populate-url-field'."
  (interactive)
  (tlon-ensure-bib)
  (tlon-bib--batch-process-keys-in-language
   "URLs"
   (lambda (key _lang)
     (citar-extras-goto-bibtex-entry key)
     (bibtex-narrow-to-entry)
     (let* ((url (bibtex-extras-get-field "url"))
	    (result
	     (if (and url (not (string-empty-p (string-trim url))))
		 (if (y-or-n-p (format "Entry %s already has a url. Overwrite? " key))
		     (progn
		       ;; remove existing url field to avoid double prompt downstream
		       (when-let ((url-bounds (bibtex-search-forward-field "url" t)))
			 (goto-char (bibtex-start-of-name-in-field url-bounds))
			 (bibtex-kill-field nil t))
		       (tlon-bib-populate-url-field)
		       'updated)
		   'skipped)
	       (tlon-bib-populate-url-field)
	       'updated)))
       (widen)
       (when (buffer-modified-p) (save-buffer))
       result))))

(declare-function ebib--cur-db "ebib-utils")
;;;###autoload
(defun tlon-bib-populate-journaltitle-fields-in-language ()
  "Populate the `journaltitle' field for all entries in the language at point.
Determine LANG code from current entry's `langid'. For each BibTeX key found
in the corresponding site articles directory, set `journaltitle' to the value
returned by (tlon-uqbar-front-get-message LANG \"HomePage\" \"Title\").
If the field is already set, prompt before overwriting."
  (interactive)
  (tlon-ensure-bib)
  (let (jt)
    (tlon-bib--batch-process-keys-in-language
     "journaltitle"
     (lambda (key lang)
       (unless jt
	 (setq jt (tlon-uqbar-front-get-message lang "HomePage" "title"))
	 (unless (and jt (not (string-empty-p jt)))
	   (user-error "Could not determine journaltitle for language %s" lang)))
       (citar-extras-goto-bibtex-entry key)
       (when (derived-mode-p 'ebib-index-mode)
	 (citar-extras-open-in-ebib key))
       (cond
	((derived-mode-p 'bibtex-mode)
	 (bibtex-narrow-to-entry)
	 (let* ((existing (bibtex-extras-get-field "journaltitle"))
		(result
		 (if (and existing (not (string-empty-p (string-trim existing))))
		     (if (y-or-n-p (format "Entry %s already has a journaltitle. Overwrite? " key))
			 (progn
			   (bibtex-set-field "journaltitle" jt)
			   'updated)
		       'skipped)
		   (bibtex-set-field "journaltitle" jt)
		   'updated)))
	   (widen)
	   (when (buffer-modified-p) (save-buffer))
	   result))
	((derived-mode-p 'ebib-entry-mode 'ebib-index-mode)
	 (let* ((existing (ebib-extras-get-field "journaltitle"))
		(result
		(if (and existing (not (string-empty-p (string-trim existing))))
		    (if (y-or-n-p (format "Entry %s already has a journaltitle. Overwrite? " key))
			(progn
			  (ebib-extras-set-field "journaltitle" jt)
			  'updated)
		      'skipped)
		  (ebib-extras-set-field "journaltitle" jt)
		  'updated)))
	   (when (fboundp 'ebib-save-current-database)
	     (ignore-errors (ebib-save-current-database (ebib--cur-db))))
	   result))
	(t
	 (user-error "Unsupported mode: %s" major-mode)))))))

;;;;; Translation

(declare-function ebib-extras-set-field "ebib-extras")
(declare-function ebib-db-get-filename "ebib-db")
(declare-function ebib-switch-to-database "ebib")

(defun tlon-bib--switch-to-db (filename-pattern)
  "Switch to the Ebib database whose filename matches FILENAME-PATTERN.
Search through `ebib--databases' for a database whose filename contains
FILENAME-PATTERN and switch to it."
  (let ((target-db
	 (seq-find (lambda (db)
		     (when-let* ((name (ebib-db-get-filename db)))
		       (string-match-p filename-pattern name)))
		   ebib--databases)))
    (if target-db
	(ebib-switch-to-database target-db)
      (user-error "No Ebib database matching \"%s\" found" filename-pattern))))

;;;###autoload
(defun tlon-create-bibtex-translation (&optional target-code no-glossary)
  "Create a BibTeX entry representing a translation of the entry at point.
The command works in `bibtex-mode', `ebib-entry-mode' and
`ebib-index-mode'.

TARGET-CODE is the two-letter language code for the target language. If nil,
prompt the user to select a language. NO-GLOSSARY, when non-nil, disables
glossary usage during translation.

Fields set in the new entry:

- entry type: taken from the original entry (defaults to \"online\").
- key: original key followed by capitalized two-letter language code (e.g., Tr).
- langid: target language (standard name, not the code).
- title / abstract: translated with DeepL.
- author: copied from the original entry.
- journaltitle: looked-up in `tlon-site-data'.
- translation: key of the original entry.
- date: current date (YYYY-MM-DD).
- timestamp: not inserted (let tools add it later).
- url: populated with `tlon-bib-populate-url-field'."
  (interactive)
  (tlon-ensure-bib)
  (let* ((target-code (or target-code (tlon-select-language 'code 'babel)))
	 (target-lang (tlon-lookup tlon-languages-properties :standard :code target-code))
	 (mode-ebib   (derived-mode-p 'ebib-entry-mode 'ebib-index-mode))
	 (orig-key    (tlon-get-key-at-point))
	 ;; Site information remains language–specific
	 (site-name   (tlon-lookup tlon-site-data :name :language target-code))
	 (get-field   (if mode-ebib #'ebib-extras-get-field #'bibtex-extras-get-field))
	 (entry-type
	  (or (funcall get-field "=type=")
	      (when (derived-mode-p 'bibtex-mode)
		(downcase (or (bibtex-type-in-head) "online")))
	      "online"))
	 (author      (funcall get-field "author"))
	 (orig-title  (funcall get-field "title"))
	 (orig-abs    (funcall get-field "abstract"))
	 (source-lang (tlon-get-iso-code
		       (downcase (or (funcall get-field "langid") "english"))))
	 ;; DeepL translations (synchronous wrapper defined below)
	 (trans-title (tlon-bib--translate-string orig-title source-lang target-code no-glossary))
	 (trans-abs   (tlon-bib--translate-string orig-abs   source-lang target-code no-glossary))
	 (new-key     (concat orig-key (capitalize target-code)))
	 (date-now    (format-time-string "%Y-%m-%d")))
    (if mode-ebib
	;; -------- EBIB --------
	(progn
	  (tlon-bib--switch-to-db "db\\.bib")
	  (ebib-add-entry)                     ; create skeleton
	  ;; brief pause to let ebib's internal state settle before modifying the new entry
	  (sleep-for 0.05)
	  ;; change key first
	  (ebib--update-keyname new-key)
	  ;; set fields
	  (mapc (lambda (kv) (ebib-extras-set-field (car kv) (cdr kv)))
		`(("langid"      . ,target-lang)
		  ("title"       . ,trans-title)
		  ("author"      . ,author)
		  ("journaltitle" . ,site-name)
		  ("translation" . ,orig-key)
		  ("abstract"    . ,trans-abs)
		  ("date"        . ,date-now)))
	  (ebib-extras-set-field "=type=" entry-type)
	  (message "Created translation entry %s in Ebib." new-key))
      ;; -------- BIBTeX --------
      (save-excursion
	(bibtex-narrow-to-entry)
	(bibtex-end-of-entry)
	(end-of-line)
	(open-line 2)
	(forward-line 1)
	(insert (format "@%s{%s,\n"
			entry-type new-key))
	(dolist (field
		 `(("langid"      . ,target-lang)
		   ("title"       . ,trans-title)
		   ("author"      . ,author)
		   ("journaltitle". ,site-name)
		   ("translation" . ,orig-key)
		   ("abstract"    . ,trans-abs)
		   ("date"        . ,date-now)))
	  (insert (format "\t%s = {%s},\n" (car field) (cdr field))))
	;; close entry
	(insert "}\n")
	(bibtex-clean-entry)))
    (unless mode-ebib
      (bibtex-search-entry new-key))
    (tlon-bib-populate-url-field)
    (prog1 new-key
      (message "Inserted translation entry %s." new-key))))

(defun tlon-bib--translate-string (string source-lang target-lang &optional no-glossary)
  "Synchronously translate STRING from SOURCE-LANG to TARGET-LANG with DeepL.
If NO-GLOSSARY is non-nil, do not use glossary for translation. Return STRING
unchanged if translation fails."
  (if (or (not string) (string-empty-p string))
      string
    (let (result)
      (tlon-deepl-translate string target-lang source-lang
			    (lambda ()
			      (setq result (tlon-deepl-print-translation)))
                            no-glossary)
      (or result string))))

;;;###autoload
(defun tlon-bib-create-translations-from-dir (&optional dir)
  "Create translation entries for Markdown files in DIR.
DIR defaults to `default-directory'. For each Markdown file in DIR:

1. Read its YAML fields `original_key' and `title'.

2. Jump to the BibTeX entry with that key.

3. Call `tlon-create-bibtex-translation'.

4. Set the new entry's `title' to the YAML `title' value (if present).

5. Regenerate the `url' based on the updated title via
`tlon-bib-populate-url-field'."
  (interactive)
  (let* ((dir (file-name-as-directory (or dir default-directory)))
         (files (directory-files dir t "\\.md\\'"))
         (processed 0))
    (dolist (file files)
      (let ((key (ignore-errors (tlon-yaml-get-key "original_key" file))))
        (if (not key)
            (message "Skipping %s: no original_key" (file-name-nondirectory file))
          (condition-case err
              (progn
                ;; Open original entry
                (citar-extras-goto-bibtex-entry key)
                ;; Create translation (Korean, no glossary), capture new key
                (let* ((new-key (tlon-create-bibtex-translation "ko" t))
                       (yaml-title (ignore-errors (tlon-yaml-get-key "title" file))))
                  (when new-key
                    (save-excursion
                      (save-restriction
                        (widen)
                        (bibtex-search-entry new-key)
                        (bibtex-narrow-to-entry)
                        ;; If YAML title present, set it
                        (when (and yaml-title (not (string-empty-p (string-trim yaml-title))))
                          (bibtex-set-field "title" yaml-title))
                        ;; Remove existing url field (to avoid overwrite prompt)
                        (when-let ((url-bounds (bibtex-search-forward-field "url" t)))
                          (goto-char (bibtex-start-of-name-in-field url-bounds))
                          (bibtex-kill-field nil t))
                        ;; Regenerate URL based on updated title
                        (tlon-bib-populate-url-field)
                        (widen)))
                    (when (buffer-modified-p) (save-buffer))))
                (setq processed (1+ processed)))
            (error
             (message "Error processing %s (key %s): %s"
                      (file-name-nondirectory file) key (error-message-string err)))))))
    (message "Finished. Processed %d file%s."
             processed (if (= processed 1) "" "s"))
    processed))

;;;;; Convert to `Cite'

(defvar markdown-regex-link-inline)
;;;###autoload
(defun tlon-convert-links-to-cite ()
  "Prompt the user to convert each URL in the current buffer to a citation.
The user will only be prompted to convert URLs for which a BibTeX entry is
found."
  (interactive)
  (save-excursion
    (goto-char (point-min))
    (while (re-search-forward markdown-regex-link-inline nil t)
      (let* ((url (match-string-no-properties 6))
	     (key (tlon-bibliography-lookup "url" url "=key="))
	     (start (match-beginning 0))
	     (end (match-end 0)))
	(when key
	  (save-match-data
	    (when (y-or-n-p (format "Convert %s to citation with key %s? " url key))
	      (goto-char start)
	      (when (re-search-forward markdown-regex-link-inline end t)
		(replace-match (concat (format (tlon-md-get-tag-to-fill "Cite") key "" "") ".") t t)))))))))

(declare-function tlon-md-get-tag-to-fill "tlon-md")
;;;###autoload
(defun tlon-convert-bibliography-to-cite ()
  "Convert all references in a bibliography section to citations using `Cite'.
NB: This command should be run with the buffer narrowed to the section
containing the bibliography (such as the \"Further reading\" section of a tag),
since it can only handle works cited one work per line and does not handle
locators (which are not relevant in a bibliography)."
  (interactive)
  (save-excursion
    (dolist (pattern (list tlon-regexp-expanded-citation-with-link
			   tlon-regexp-expanded-citation-with-no-link))
      (goto-char (point-min))
      (while (re-search-forward pattern nil t)
	(let* ((title (match-string 1))
	       (key (tlon-bibliography-lookup "title" title "=key=")))
	  (when key
	    (replace-match (concat (format (tlon-md-get-tag-to-fill "Cite") key "" "") ".")
			   t t)))))))

(defvar citar-cache--bibliographies)
;;;###autoload
(defun tlon-bibliography-lookup (field value &optional assoc-field substring)
  "Return the ASSOC-FIELD value in the entry whose FIELD value matches VALUE.
If ASSOC-FIELD is nil, return VALUE if the entry is found, else return nil. If
SUBSTRING is non-nil, return the ASSOC-FIELD value in the entry whose FIELD
value contains VALUE as a substring."
  (let ((assoc-field (or assoc-field field)))
    (catch 'found
      (maphash (lambda (_key bibliography)
		 (let ((entries (citar-cache--bibliography-entries bibliography)))
		   (maphash (lambda (_ entry)
			      (when-let ((field-value (cdr (assoc field entry))))
				(when (if substring
					  (string-match-p (regexp-quote value) field-value)
					(string= field-value value))
				  (throw 'found (cdr (assoc assoc-field entry))))))
			    entries)))
	       citar-cache--bibliographies)
      nil)))

(defvar citar-cache--bibliographies)
(declare-function citar-cache--bibliography-entries "citar-cache")
(defun tlon-get-field-in-bibliography (field)
  "Return all FIELD values in BibTeX entries in the Tlön bibliography."
  (when (eq (hash-table-count citar-cache--bibliographies) 0)
    (user-error "No bibliographies cached; please run `M-x citar-insert-citation' (`H-/')"))
  (let (fields)
    (maphash (lambda (_key bibliography)
	       (when-let ((entries (citar-cache--bibliography-entries bibliography)))
		 (maphash (lambda (_ entry)
			    (when-let ((value (cdr (assoc field entry))))
			      (push value fields)))
			  entries)))
	     citar-cache--bibliographies)
    fields))

(declare-function citar-cache--get-bibliography "citar-cache")
(defun tlon-bib-get-keys-in-file (file)
  "Return a list of all BibTeX keys in FILE, using the citar cache.
FILE should be the absolute path to the BibTeX file.
Ensures the file is cached by citar if not already."
  (let* ((bib (citar-cache--get-bibliography (file-truename file))) ; Get/cache bibliography
	 (entries (citar-cache--bibliography-entries bib)))
    (map-keys entries)))

(defun tlon-bib-replace-keys-with-citations (&optional file audio language)
  "Replace all BibTeX keys in FILE with CSL-defined citations.
If FILE is nil, use the current buffer.

By default, export citations in \"short\" or \"long\" format depending on what
the tag specified. If AUDIO is non-nil, export all citations in \"audio\" format
instead.

LANGUAGE is the two-letter code of the language the citations are rendered in.
If nil, use the language of FILE's repo."
  (interactive)
  (if-let ((file (or file (buffer-file-name))))
      (with-current-buffer (find-file-noselect file)
	(tlon-bib-do-replace-keys-with-citations
	 audio (or language (tlon-get-language-in-file file 'error))))
    (tlon-bib-do-replace-keys-with-citations
     audio (or language (user-error "Buffer visits no file: specify the language")))))

(declare-function tlon-md-get-tag-pattern "tlon-md")
(defun tlon-bib-do-replace-keys-with-citations (audio language)
  "Perform the actual replacement of BibTeX keys with CSL-defined citations.
By default, export citations in \"short\" or \"long\" format depending on what
the tag specified. If AUDIO is non-nil, export all citations in \"audio\" format
instead. LANGUAGE is the two-letter code of the language the citations are
rendered in."
  (let ((pattern (tlon-md-get-tag-pattern "Cite"))
	keys)
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward pattern nil t)
	(push (match-string-no-properties 3) keys))
      (when keys
	(let ((citations (tlon-bib-get-citations (delete-dups (nreverse keys)) language)))
	  (goto-char (point-min))
	  (while (re-search-forward pattern nil t)
	    (let* ((key (match-string-no-properties 3))
		   (short-p (string-match-p "short" (or (match-string-no-properties 6) "")))
		   (style (if audio
			      (if short-p "short-audio" "long-audio")
			    (if short-p "short" "long"))))
	      (replace-match (gethash style (gethash key citations)) t t))))))))

(defun tlon-bib-get-citations (keys language)
  "Return the citations of KEYS as rendered on a page in LANGUAGE.
The value is a hash table from each key to a hash table from each citation
style (\"long\", \"short\", \"long-audio\", \"short-audio\") to its text.
The citations are rendered by `uqbar-tools citations' with the site's own code,
from the local bib files, so no build of the site is needed. Signal a
`user-error' if it fails, for example because a key is in no bib file."
  (message "Rendering %d citation(s)..." (length keys))
  (tlon-bib-call-uqbar-tools "Could not render citations"
			     "citations" "--lang" language keys))

(defun tlon-bib-call-uqbar-tools (failure &rest args)
  "Run `uqbar-tools' with ARGS and return its output, parsed as JSON.
ARGS are strings or lists of strings. Signal a `user-error' beginning with
FAILURE, followed by what the command printed to stderr, if it fails."
  (unless (file-executable-p tlon-bib-uqbar-tools)
    (user-error "`uqbar-tools' not found at %s; set `tlon-bib-uqbar-tools'"
		tlon-bib-uqbar-tools))
  (let ((stderr-file (make-temp-file "tlon-bib-uqbar-tools-stderr")))
    (unwind-protect
	(with-temp-buffer
	  (let ((exit-code (apply #'call-process tlon-bib-uqbar-tools nil
				  (list (current-buffer) stderr-file) nil
				  (flatten-list args))))
	    (unless (eql exit-code 0)
	      (user-error "%s: %s" failure
			  (string-trim (with-temp-buffer
					 (insert-file-contents stderr-file)
					 (buffer-string)))))
	    (json-parse-string (buffer-string))))
      (delete-file stderr-file))))

(defun tlon-bib-replace-keys-with-citations-in-dir (&optional audio)
  "Recursively replace all BibTeX keys with CSL-defined citations in current dir.

By default, export citations in \"short\" or \"long\" format depending on what
the tag specified. If AUDIO is non-nil, export all citations in \"audio\" format
instead."
  (interactive)
  (let ((files (directory-files-recursively default-directory "\\.md$")))
    (dolist (file files)
      (tlon-bib-replace-keys-with-citations file audio))))

(defun tlon-bib-find-next-entry-with-missing-field (field)
  "For each entry in the current BibTeX buffer, check if FIELD’s value is missing."
  (interactive (list (completing-read "Field: " bibtex-extras-biblatex-fields nil t)))
  (bibtex-next-entry)
  (while (or (bibtex-extras-get-field field)
	     (bibtex-extras-get-field "crossref"))
    (bibtex-next-entry)))

;;;;;; Citation replacement (batching)

(defun tlon-bib--replace-citations-in-files (files &optional label)
  "Replace citations in FILES using the AI agent, batching requests.

FILES is a list of file paths. LABEL, when non-nil, is used for progress
messages.

If the number of FILES exceeds `tlon-bib-replace-citations-max-concurrent',
process them in batches of that size, starting the next batch only after all
requests in the current batch have finished."
  (let* ((files (delq nil (mapcar #'expand-file-name files)))
	 (pending (copy-sequence files))
	 (batch-size (max 1 tlon-bib-replace-citations-max-concurrent))
	 (batch-num 0)
	 (label (or label "file")))
    (unless files
      (user-error "No files selected"))
    (cl-labels
	((start-next-batch ()
	   (when pending
	     (cl-incf batch-num)
	     (let* ((batch (cl-subseq pending 0 (min batch-size (length pending))))
		    (remaining (nthcdr (length batch) pending))
		    (done 0)
		    (total (length batch))
		    (failures 0))
	       (setq pending remaining)
	       (message "Starting batch %d (%d %s%s)..."
			batch-num total label (if (= total 1) "" "s"))
	       (dolist (file batch)
		 (tlon-bib--replace-citations-in-file
		  file
		  (lambda (_file ok)
		    (cl-incf done)
		    (unless ok (cl-incf failures))
		    (when (= done total)
		      (message "Finished batch %d (%d ok, %d failed)."
			       batch-num (- total failures) failures)
		      (start-next-batch)))))))))
      (message "Processing %d %s%s (batch size: %d)..."
	       (length files) label (if (= (length files) 1) "" "s") batch-size)
      (start-next-batch))))

;;;###autoload
(defun tlon-bib-check-bibkeys (&optional file)
  "Check if all BibTeX keys in FILE are valid.
If FILE is not provided, use the file visited by the current buffer. If a
region is selected, check only the region."
  (interactive)
  (let* ((text (if (use-region-p)
		   (buffer-substring-no-properties (region-beginning) (region-end))
		 (let ((filename (or file (buffer-file-name))))
		   (if filename
		       (with-temp-buffer
			 (insert-file-contents filename)
			 (buffer-string))
		     (buffer-string)))))
	 (pattern (tlon-md-get-tag-pattern "Cite"))
	 invalid-keys)
    (with-temp-buffer
      (insert text)
      (goto-char (point-min))
      (while (re-search-forward pattern nil t)
	(let ((key (match-string-no-properties 3)))
	  (when key
	    (unless (tlon-bibliography-lookup "=key=" key)
	      (push key invalid-keys))))))
    (if invalid-keys
	(message "Invalid BibTeX keys found: %s" (mapconcat #'identity (delete-dups invalid-keys) ", "))
      (message "All BibTeX keys are valid."))))

;;;;; Abstracts

;;;;;; Translations

(defun tlon-read-abstract-translations (&optional code-or-language)
  "Read abstract translations for CODE-OR-LANGUAGE as an alist (KEY . TEXT).
CODE-OR-LANGUAGE may be a two-letter code (e.g., \"es\") or a standard language
name (e.g., \"spanish\")."
  (tlon-read-json (tlon-bib--abstracts-file code-or-language) 'alist 'list 'string))

(defun tlon-write-abstract-translations (data &optional code-or-language)
  "Write DATA (alist of (KEY . TEXT)) to the store for CODE-OR-LANGUAGE.
CODE-OR-LANGUAGE may be a two-letter code (e.g., \"es\") or a standard language
name (e.g., \"spanish\")."
  (let* ((file (tlon-bib--abstracts-file code-or-language))
         (dir  (file-name-directory file)))
    (when (and (stringp dir) (not (file-directory-p dir)))
      (make-directory dir t))
    (tlon-write-data file data)))

(defun tlon-bib--abstracts-file (code-or-language)
  "Return the abstract-translations.json path for CODE-OR-LANGUAGE.
CODE-OR-LANGUAGE may be a two-letter code or a standard language name."
  (let* ((base (tlon-bib--abstracts-base-dir))
         (code (tlon-bib--ensure-lang-code code-or-language)))
    (file-name-concat base code "abstract-translations.json")))

(defun tlon-bib--abstracts-base-dir ()
  "Return the base directory for per-language abstract translations.

This resolves to the \"json\" directory inside the babel-refs repo."
  (let ((repo (tlon-repo-lookup :dir :name "babel-refs")))
    (unless repo
      (user-error "Could not locate babel-refs repo"))
    (file-name-concat repo "json")))

(defun tlon-bib--ensure-lang-code (code-or-language)
  "Return a two-letter code for CODE-OR-LANGUAGE.
Accepts either a language CODE (e.g., \"es\") or a standard language NAME
\\=(e.g., \"spanish\"). Signals a `user-error' if it cannot be resolved."
  (unless (and code-or-language
               (stringp code-or-language)
               (not (string-blank-p code-or-language)))
    (user-error "Language code or name is required"))
  (let* ((value (downcase code-or-language))
         (as-code (tlon-lookup tlon-languages-properties :code :code value))
         (code (or as-code
                   (tlon-lookup tlon-languages-properties :code :standard value))))
    (unless code
      (user-error "Unrecognized language: %s" code-or-language))
    code))

(defun tlon-add-abstract-translation (key target-lang translation &optional overwrite var)
  "Add TRANSLATION for KEY in per-language store TARGET-LANG.
If a translation already exists, do nothing unless OVERWRITE is non-nil. If KEY
is not present, add a new entry for this KEY. When VAR is non-nil, update that
variable (alist of (KEY . TEXT)) instead of writing to disk."
  (let* ((data (or (and var (symbol-value var))
                   (tlon-read-abstract-translations target-lang)))
         (cell (assoc key data)))
    (if cell
        (when overwrite
          (setcdr cell translation))
      (push (cons key translation) data))
    (if var
        (set var data)
      (tlon-write-abstract-translations data target-lang))))

;;;###autoload
(defun tlon-get-abstract-translation (bibkey code &optional translations)
  "Return the translated abstract TEXT for BIBKEY in language CODE.
If TRANSLATIONS is nil, read the per-language store for CODE. Return nil if not
found."
  (let* ((translations (or translations (tlon-read-abstract-translations code)))
         (cell (assoc bibkey translations)))
    (and cell (cdr cell))))

(declare-function tlon-deepl-translate "tlon-deepl")
(declare-function tlon-deepl-print-translation "tlon-deepl")
;; TODO: include BibTeX entry as context so that DeepL can use correct genders, plurals, etc.
(defun tlon-translate-abstract (&optional key target-lang source-lang var)
  "Translate the abstract of KEY from SOURCE-LANG to TARGET-LANG.
If KEY is nil, use the key of the entry at point. If TARGET-LANG is nil, prompt
the user to select a language. If VAR is non-nil, save the translation in VAR;
otherwise, save it to `tlon-file-abstract-translations'."
  (interactive)
  (when-let* ((get-field (tlon-bib--get-field-fn))
	      (key (or key (tlon-get-key-at-point)))
	      (abstract (funcall get-field "abstract"))
	      (source-lang (or source-lang
			       (tlon-lookup tlon-languages-properties :code :name (funcall get-field "langid"))))
	      (target-lang (or target-lang (tlon-select-language 'code 'babel))))
    (tlon-deepl-translate (tlon-bib-remove-braces abstract) target-lang source-lang
			  (tlon-translate-abstract-callback key target-lang nil var))))

(defun tlon-translate-abstracts (&optional target-lang source-lang overwrite var)
  "Translate multiple abstracts in the current buffer.
TARGET-LANG is the target language of the translation. If SOURCE-LANG is nil,
use the language of the `langid' field. If OVERWRITE is non-nil, overwrite the
existing translation. If VAR is non-nil, save the translations in VAR;
otherwise, save them in `tlon-file-abstract-translations'.

Set the value of `dotimes' below to a few hundreds and repeat the command until
all abstracts are translated. Use VAR to save the translations in a variable,
since otherwise the file will be overwritten each time, causing repeated errors.

Make sure the relevant glossaries are loaded before running this function."
  (tlon-ensure-bibtex)
  (widen)
  (dotimes (_ 2000)
    (bibtex-next-entry)
    (bibtex-narrow-to-entry)
    (let ((key (bibtex-extras-get-key)))
      (when (or overwrite (not (alist-get key (symbol-value var) nil nil #'string=)))
	(tlon-translate-abstract key target-lang source-lang var))
      (widen))))

(defun tlon-translate-abstract-callback (key target-lang &optional overwrite var)
  "Callback for `tlon-translate-abstract'.
KEY is the key of the entry and TARGET-LANG is the target language of the
translation. If OVERWRITE is non-nil, overwrite the existing translation. If VAR
is non-nil, save the translations in VAR; otherwise, save them in the
per-language JSON file."
  (let ((translation (tlon-deepl-print-translation)))
    (tlon-add-abstract-translation key target-lang translation overwrite var)
    (when (null var)
      (tlon-bib-unescape-escaped-characters (tlon-bib--abstracts-file target-lang)))))

;;;;;; Report

;;;###autoload
(defun tlon-bib-entries-report ()
  "Return a report about the BibTeX buffer at point."
  (interactive)
  (tlon-bib-load-excluded-keys)
  (save-excursion
    (widen)
    (goto-char (point-min))
    (let (no-abstract short-abstracts long-abstracts minimal-abstracts)
      (while (bibtex-next-entry)
	(bibtex-narrow-to-entry)
	(let ((key (bibtex-extras-get-key)))
	  (unless (or (member key tlon-bib-excluded-keys)
		      (bibtex-extras-get-field "crossref"))
	    (if (re-search-forward "^[[:blank:]]+abstract = {" nil t)
		(let* ((begin (point))
		       (end (progn (bibtex-next-field t) (beginning-of-line) (left-char 3) (point))))
		  (cond ((> (count-words begin end) tlon-max-abstract-length)
			 (push key long-abstracts))
			((< (count-words begin end) 10)
			 (push key minimal-abstracts))
			((< (count-words begin end) tlon-min-abstract-length)
			 (push key short-abstracts))))
	      (push key no-abstract)))
	  (widen)))
      (setq long-abstracts (tlon-bib-remove-translated-entries long-abstracts)
	    short-abstracts (tlon-bib-remove-translated-entries short-abstracts)
	    minimal-abstracts (tlon-bib-remove-translated-entries minimal-abstracts)
	    no-abstract (tlon-bib-remove-translated-entries no-abstract))
      (let ((buffer-name "*tlon-bib-entries-report*"))
	(with-current-buffer (get-buffer-create buffer-name)
	  (erase-buffer)
	  (insert (format "Abstracts above maximum length (%s words): %s

Abstracts below minimum length (%s words): %s

Abstracts with fewer than 10 words: %s

No abstract: %s"
			  tlon-max-abstract-length long-abstracts
			  tlon-min-abstract-length short-abstracts
			  minimal-abstracts
			  no-abstract))
	  (pop-to-buffer buffer-name))))))

(declare-function citar-extras-open-in-ebib "citar-extras")
(defun tlon-bib-remove-translated-entries (list)
  "Remove entries in LIST if they are translated entries."
  (let (new-list)
    (dolist (key list new-list)
      (save-window-excursion
	(citar-extras-open-in-ebib key)
	(unless (ebib-extras-get-field "translation")
	  (push key new-list))))))

(defun tlon-bib-save-excluded-keys ()
  "Save the excluded citation keys to the file."
  (with-temp-file tlon-bib-excluded-keys-file
    (insert ";;; Tlon excluded keys -*- lexical-binding: t -*-\n\n")
    (insert ";; This file contains the keys to be excluded from `tlon-bib-entries-report'.\n\n")
    (insert "(setq tlon-bib-excluded-keys '")
    (prin1 tlon-bib-excluded-keys (current-buffer))
    (insert ")\n\n(provide 'tlon-bib-excluded-keys)")))

(defun tlon-bib-load-excluded-keys ()
  "Load the excluded keys from the file."
  (let ((file tlon-bib-excluded-keys-file))
    (when (file-exists-p file)
      (load file))))

(defun tlon-bib-add-to-excluded-keys (string)
  "Add STRING of key symbols to the list of keys no needing an abstract."
  (interactive (list (read-string "Key(s): " (thing-at-point 'word))))
  (tlon-bib-load-excluded-keys)
  (dolist (key (split-string string))
    (push key tlon-bib-excluded-keys))
  (tlon-bib-save-excluded-keys))

;;;;; Monitor field values

(declare-function tlon-translate-abstract "tlon-deepl")
(defun tlon-bib-field-modified (field value key)
  "Act when FIELD is set to VALUE in a BibTeX entry with KEY."
  (cond ((string= field "abstract")
	 (tlon-translate-abstract value key))))

(defun tlon-bib-remove-braces (string)
  "Remove braces from STRING."
  (when string
    (replace-regexp-in-string "[{}]" "" string)))

(defun tlon-bib-bibtex-set-field-advice (orig-fun &rest args)
  "Advice to catch modifications to BibTeX fields in `bibtex-mode'.
ORIG-FUN is the original function, ARGS are the arguments passed to it."
  (let ((field (nth 0 args))
	(value (nth 1 args)))
    (apply orig-fun args)
    (tlon-bib-field-modified field value (bibtex-extras-get-key))))

;; (advice-add 'bibtex-set-field :around #'tlon-bib-bibtex-set-field-advice)

(defun tlon-bib-ebib-set-field-advice (orig-fun &rest args)
  "Advice to catch modifications to BibTeX fields in `ebib-entry-mode'.
ORIG-FUN is the original function, ARGS are the arguments passed to it."
  (let ((field (nth 0 args))
	(value (nth 1 args)))
    (apply orig-fun args)
    (tlon-bib-field-modified field value (ebib--get-key-at-point))))

;; (advice-add 'ebib-set-field-value :around #'tlon-bib-ebib-set-field-advice)

;;;;; Misc

(declare-function files-extras-lines-to-list "files-extras")
(declare-function zotra-extras-add-multiple-urls "zotra-extras")
(defun tlon-bib-add-multiple-urls-from-file (file)
  "Prompt user for FILE with a list of URLs and add each to `tlon-file-fluid'."
  (let* ((urls (delete-dups (files-extras-lines-to-list file)))
	 (missing-urls (seq-filter (lambda (url)
				     (not (tlon-bibliography-lookup "url" url)))
				   urls)))
    (zotra-extras-add-multiple-urls missing-urls tlon-file-fluid)))

(declare-function zotra-extras-add-entry "zotra-extras")
;;;###autoload
(defun tlon-create-bibtex-original ()
  "Add a new original BibTeX entry."
  (interactive)
  (zotra-extras-add-entry nil nil tlon-file-fluid))

;;;;; Bibliographic Reference Extraction

(defconst tlon-bib-get-bibkeys-prompt
  "You are an expert bibliographic database lookup tool. You will be given an 'Input Reference' string and a 'Database' in JSON format containing bibliographic entries.\n\nYour task is to find the *single best matching entry* in the Database for the Input Reference. The match should be based on semantic similarity (author, title, year), even if the strings are not identical. \n\nOnce you find the best match, you must return *only* the value of the 'key' field for that matching entry. Do not return anything else - no explanations, no 'The key is:', just the key string itself.\n\nIf you cannot find a reasonably good match in the Database, return the exact string 'NOT_FOUND'.\n\nInput Reference:\n%s\n\nDatabase:\n```json\n%s\n```\n\nKey:"
  ;; %s will be the single input reference
  ;; %s will be the single input reference
  ;; %s will be the JSON database string
  "Prompt for finding a BibTeX key for a single reference against a JSON database.")

(defconst tlon-bib-extract-exact-references-prompt
  (format "You are an expert academic assistant. Please carefully scan the following text and extract all bibliographic references you can find.%s Return each distinct reference *exactly* as it appears in the text, including all original punctuation and spacing. Each reference should be on a new line. Do not include any commentary, numbering, or bullet points, just the exact reference strings themselves."
	  tlon-ai-string-wrapper)
  "Prompt for extracting bibliographic references exactly as found.")

(defconst tlon-bib-get-bibkeys-batch-prompt
  "You are an expert bibliographic database lookup tool. You will be given a list of 'Input References' (one per line) and a 'Database' in JSON format containing bibliographic entries.\n\nYour task is to find the *single best matching entry* in the Database for *each* Input Reference. The match should be based on semantic similarity (author, title, year), even if the strings are not identical.\n\nReturn a list of keys, one per line, corresponding *exactly* to the order of the Input References. For each Input Reference:\n- If you find a good match, return the value of the 'key' field for that entry.\n- If you cannot find a reasonably good match, return the exact string 'NOT_FOUND'.\n\nDo not return anything else - no explanations, no numbering, just the list of keys (or 'NOT_FOUND'), one per line.\n\nInput References:\n```\n%s\n```\n\nDatabase:\n```json\n%s\n```\n\nKeys:"
  ;; %s will be the newline-separated list of input references
  ;; %s will be the JSON database string
  "Prompt for finding BibTeX keys for multiple references against a JSON database.")

;;;;; Citation Replacement

;; Format arguments for `tlon-bib-replace-citations-prompt' (supplied by
;; `tlon-bib-replace-citations-prompt-examples'):
;;   1 (%1$s) — cite format pattern, e.g. `<Cite bibKey="KEY" />'
;;   2 (%s)   — example: single cite with context
;;   3 (%s)   — example: cite inside parentheses
;;   4 (%s)   — example: full citation replacement
;;   5 (%5$s) — example: cite with locator
;;   6 (%s)   — additional note (e.g. consecutive-citation syntax)
;; After the first `format' pass, the remaining `%%s' become `%s' and are
;; filled by the second `format' call with FILE and FILE-CONTENTS.
(defconst tlon-bib-replace-citations-prompt
  "You are an expert academic editor. Your task is to process a text file, identify all bibliographic citations within it, and replace them with structured citation tags.

Here is the process you must follow:
1. Locate all the citations in the text provided at the end of these instructions. The citations may appear in a variety of different formats. Some examples: 'Hutchinson (2021)', 'Smith, 2019', 'see Jones et al., forthcoming', 'Nick Bostrom (2019) [The vulnerable world hypothesis](https://doi.org/10.1111/1758-5899.12718), *Global Policy*, vol. 10, pp. 455–476', '[Smith KF, Sax DF, Lafferty KD. Evidence for the role of infectious disease in species extinction and endangerment. Conserv Biol. 2006 Oct;20(5):1349-57.]', etc. You should use your common sense to determine whether a string is or isn't a citation.
2. Note: some citations may have already been processed. These citations have the format `%1$s`. You should completely IGNORE all of these citations: just leave them as they are.
3. For each citation you find, determine if the cited works exist using the `search_bibliography` tool. This tool will return the unique BibTeX key for the entry if a match is found.
4. If a citation includes a link to a web page, you may need to use the `fetch_content` and `search` tools to identify the work before looking it up in the bibliography. NB: you don't need to open every link you find in the text; you only need to open links that are part of a citation.
5. Once you have the BibTeX key (e.g., 'Hutchinson2021WhatGivesMe'), you must replace the original citation string in the text with the format `%1$s`. For example, replace 'Hutchinson (2021)' with %s If the original citation was enclosed in parentheses or square brackets, keep those delimiters and replace only the citation string inside them. For example, replace '(Finney 2008)' with '%s'. If the citation included a link, do not keep it. For example, replace 'Nick Bostrom (2019) [The vulnerable world hypothesis](https://doi.org/10.1111/1758-5899.12718), *Global Policy*, vol. 10, pp. 455–476' with '%s'.%s
7. Occasionally, when the citation intends to refer to a specific part of a work, it will contain a 'locator'. In these cases, you should include the locator within the citation. For example, replace 'Hutchinson (2021): pp. 822–824' with '%5$s'. Sometimes the abbreviation of the locator specifying the entity being referred to (‘pp.', 'ch.', etc) may be omitted. In these cases, you should use your judgment to figure out what abbreviation should be inserted as part of the locator. For example, replace 'Hutchinson (2021): 822–824' with '%5$s'. The main locators are: \"book\" (\"bk.\"), \"chapter \" (\"chap.\"), \"figure\" (\"fig.\"), \"note\" (\"n.\"), \"page\" (\"p.\"), \"section\" (\"sec.\"), and \"volume\" (\"vol.\"); and the corresponding plurals: \"books\" (\"bks.\"), \"chapter \" (\"chaps.\"), \"figures\" (\"figs.\"), \"notes\" (\"nn.\"), \"pages\" (\"pp.\"), \"sections\" (\"secs.\"), and \"volumes\" (\"vols.\").
8. Enclose those citation that you are unable to find in my bibliography between '{!' and '!}', so that they can be easily identified later. For example, replace 'Smith, 2019' with '{!Smith, 2019!}'. NOTE: if a citation you can't find includes a link, do NOT remove it. For example, if you can't find 'Ajay K. Kohli & Bernard J. Jaworski (1990) [Market orientation: the construct, research propositions, and managerial implications](https://doi.org/10.1177/002224299005400201), *Journal of Marketing*, vol. 54, pp. 1–18', repalce it with '{!Ajay K. Kohli & Bernard J. Jaworski (1990) [Market orientation: the construct, research propositions, and managerial implications](https://doi.org/10.1177/002224299005400201), *Journal of Marketing*, vol. 54, pp. 1–18!}'.
8. After identifying all citations and their keys, use the `edit_file` tool to apply all the replacements to `%%s', which is the file from which the text was taken. You should perform all edits in a single operation if possible.

  Here is the text:

%%s"
  "Prompt for replacing citations with BibTeX keys.")

(defconst tlon-bib-replace-citations-prompt-examples
  '(("<Cite bibKey=\"KEY\" />" . "[cite:@KEY]")
    ("'<Cite bibKey=\"Hutchinson2021WhatGivesMe\" />'. (Note that there is a space between the final quote and the forward slash.)" . "'[cite:@Hutchinson2021WhatGivesMe]'.")
    ("(<Cite bibKey=\"Finney2008NamingBeliefs\" />)" . "[cite:@Finney2008NamingBeliefs]")
    ("<Cite bibKey=\"Bostrom2019VulnerableWorldHypothesis\" />" . "[cite:@Bostrom2019VulnerableWorldHypothesis]")
    ("<Cite bibKey=\"Hutchinson2021WhatGivesMe\" locator=\"pp. 822–824\" />" . "[cite:@Hutchinson2021WhatGivesMe, pp. 822–824]")
    ("" . " Sometimes there are two or more consecutive citations, separated by ';' or some other delimiter. Do don’t need to write the entire citation format for each of them. Instead, write '[cite:@KEY1;@KEY2;etc]'. For example, '[cite:@AgainstMalariaFoundation2021NetDistributionsWorld]'."))
  "List of cons cells with examples for Mardown and Org-mode citation replacement.")

(defconst tlon-bib-add-missing-citations-prompt
  "You are an expert academic assistant. Your task is to process a text and add missing bibliographic entries to a BibTeX file.

Here is the process you must follow:
1. In the text provided at the end of these instructions, find all citations enclosed in `{!` and `!}`.
2. For each citation found, you must find a unique identifier for the work, such as a URL, DOI, or ISBN. The citation string itself may contain it. If not, you must use the `search` tool to find one online.
3. When you succeed in finding an identifier, use the `add_bib_entry` tool to add a new entry to the bibliography file. The `bibfile` parameter for this tool MUST be '%s'. The `identifier` parameter should be the URL, DOI, or ISBN you found. Rarely, `add_bib_entry` may fail to add the work. In these cases, just proceed to the next missing citation.
4. After adding the entry, replace the original citation string in the text with the format `<Cite bibKey=\"KEY\" />`, where `KEY` is the BibTeX key generated by the `add_bib_entry` tool. This key is returned by 'add_bib_entry' after adding the entry. For example, if they key corresponding to '{!Smith, 2019!}' is 'Liu2021Covid19And', you should replace '{!Smith, 2019!}' with '<Cite bibKey=\"Smith2019EarlyCovidVaccines\" />'.
5. If you do not find a unique identifier for a citation, you must leave it as is. Do NOT try to find an alternative work or entry to replace it with. Just leave the citation as '{!CITATION!}'.
6. After processing all missing citations, use the `edit_file` tool to apply all the replacements to `%s', which is the file from which the text was taken. You should perform all edits in a single operation if possible.

Here is the text: %s"
  "Prompt for adding missing citations to the bibliography.")

;;;;;; Bibkey Lookup Command and Helpers

(defvar tlon-bib--bibkey-state nil
  "Internal state variable for asynchronous bibkey lookup.")

(defun tlon-bib--parse-batch-keys (response info num-references state-var)
  "Parse RESPONSE into a list of keys, validating the count.
INFO is the response metadata. NUM-REFERENCES is the expected number of keys.
STATE-VAR is the symbol of the state variable to clean up on failure.
Returns the list of keys on success, or nil on failure."
  (unless response
    (message "AI batch request failed. Status: %s" (plist-get info :status))
    (set state-var nil)
    (cl-return-from tlon-bib--parse-batch-keys nil))
  (let ((returned-keys (split-string (string-trim response) "\n" t)))
    (unless (= (length returned-keys) num-references)
      (message "Error: AI returned %d keys, but %d references were sent. Aborting replacements."
	       (length returned-keys) num-references)
      (message "AI Response:\n%s" response)
      (set state-var nil)
      (cl-return-from tlon-bib--parse-batch-keys nil))
    returned-keys))

(defun tlon-bib--apply-replacements-in-buffer (source-buffer replacements state-var)
  "Apply REPLACEMENTS in SOURCE-BUFFER, cleaning up STATE-VAR when done.
REPLACEMENTS is a list of (START END TEXT) triples. They are sorted in reverse
position order before applying to preserve positions. Returns a cons
\(REPLACEMENTS-MADE . ERRORS-OCCURRED)."
  (unless (buffer-live-p source-buffer)
    (message "Source buffer is no longer live. Aborting replacements.")
    (set state-var nil)
    (cl-return-from tlon-bib--apply-replacements-in-buffer nil))
  (setq replacements (sort replacements (lambda (a b) (> (car a) (car b)))))
  (let ((replacements-made 0)
	(errors-occurred 0))
    (with-current-buffer source-buffer
      (dolist (replacement replacements)
	(let ((start (nth 0 replacement))
	      (end (nth 1 replacement))
	      (text (nth 2 replacement)))
	  (if (or (string= text "NOT_FOUND") (string= text "ERROR_AI"))
	      (progn
		(message "No valid key for text at %d-%d (Result: %s). Skipping." start end text)
		(cl-incf errors-occurred))
	    (goto-char start)
	    (delete-region start end)
	    (insert (format "<Cite bibKey=\"%s\" />" text))
	    (cl-incf replacements-made)))))
    (set state-var nil)
    (cons replacements-made errors-occurred)))

(defun tlon-bib--batch-bibkey-result-handler (response info)
  "Callback function to handle the result of a batch bibkey lookup.
Parses the newline-separated keys, associates them with original references, and
triggers replacements. RESPONSE is the AI's response, INFO is the response info."
  (cl-block tlon-bib--batch-bibkey-result-handler
    (let* ((state tlon-bib--bibkey-state)
	   (references-with-pos (plist-get state :references-with-pos))
	   (num-references (length references-with-pos)))

      (when-let ((returned-keys (tlon-bib--parse-batch-keys
				 response info num-references
				 'tlon-bib--bibkey-state)))
	;; Associate keys with positions
	(let ((results '()))
	  (dotimes (i num-references)
	    (let* ((entry (nth i references-with-pos))
		   (start-pos (nth 1 entry))
		   (end-pos (nth 2 entry))
		   (key (nth i returned-keys)))
	      (push (list start-pos end-pos key) results)))
	  (setf (plist-get state :results) (nreverse results))
	  (setq tlon-bib--bibkey-state state)
	  (tlon-bib--apply-bibkey-replacements))))))

(defun tlon-bib--apply-bibkey-replacements ()
  "Apply the BibTeX key replacements in the source buffer."
  (cl-block tlon-bib--apply-bibkey-replacements
    (let* ((state tlon-bib--bibkey-state)
	   (results (plist-get state :results))
	   (source-buffer (plist-get state :source-buffer)))
      (pcase-let ((`(,made . ,errors)
		   (tlon-bib--apply-replacements-in-buffer
		    source-buffer results 'tlon-bib--bibkey-state)))
	(when made
	  (message "BibTeX key replacement complete. Replaced %d reference(s). Skipped %d due to errors or no match."
		   made errors))))))

;;;;;; Extract and Replace Command

(defvar tlon-bib--extract-replace-state nil
  "Internal state variable for asynchronous reference extraction and replacement.")

(defun tlon-bib--extract-references-exact-callback (response info)
  "Callback for the initial reference extraction.
Finds positions and starts key lookup. RESPONSE is the AI's response, INFO is
the response info."
  (if (not response)
      (progn
	(setq tlon-bib--extract-replace-state nil) ; Clean up state
	(tlon-ai-callback-fail info))
    (let* ((state tlon-bib--extract-replace-state)
	   (extracted-refs (split-string (string-trim response) "\n" t)))
      (setf (plist-get state :extracted-references) extracted-refs)
      (message "AI extracted %d potential references. Finding positions..." (length extracted-refs))
      (setf (plist-get state :reference-positions)
	    (tlon-bib--find-reference-positions
	     extracted-refs
	     (plist-get state :source-buffer)
	     (plist-get state :region-start)
	     (plist-get state :region-end)))
      (let ((unique-refs (cl-delete-duplicates
			  (mapcar #'car (plist-get state :reference-positions)) :test #'string=)))
	(setf (plist-get state :unique-references) unique-refs)
	(setf (plist-get state :keys-to-fetch) (length unique-refs))
	(setf (plist-get state :key-map) (make-hash-table :test 'equal))
	(if (zerop (plist-get state :keys-to-fetch))
	    (progn
	      (message "No references found or positions located.")
	      (setq tlon-bib--extract-replace-state nil)) ; Clean up
	  (message "Found positions for %d unique references. Requesting BibTeX keys in batch..." (length unique-refs))
	  (tlon-bib--get-keys-for-extracted-references)))))) ; Start batch key lookup

(defun tlon-bib--find-reference-positions (references buffer beg end)
  "Search for occurrences of REFERENCES strings within BUFFER between BEG and END.
Returns an alist: (ref-string . list-of-(start . end))."
  (let ((positions-alist '()))
    (with-current-buffer buffer
      (dolist (ref references positions-alist)
	(let ((ref-positions '()))
	  (save-excursion
	    (goto-char end) ; Start searching backwards from the end
	    (while (search-backward ref beg t)
	      (let* ((match-start (match-beginning 0))
		     (match-end (match-end 0))
		     (line-start (line-beginning-position))
		     (adjusted-start match-start))
		;; Check if the match is preceded by a footnote marker at line start
		(save-excursion
		  (goto-char match-start)
		  (when (and (= (point) line-start) ; Ensure match starts exactly at line beginning
			     (looking-at "\\[\\^[0-9]+\\]: "))
		    ;; If marker found, adjust start position past the marker
		    (setq adjusted-start (match-end 0))))
		(push (cons adjusted-start match-end) ref-positions))))
	  (when ref-positions
	    (push (cons ref ref-positions) positions-alist)))))))

(defun tlon-bib--get-keys-for-extracted-references ()
  "Initiate a single batch request to get BibTeX keys for extracted references."
  (let* ((state tlon-bib--extract-replace-state)
	 (unique-refs (plist-get state :unique-references))
	 (db-string (plist-get state :db-string)))
    (if (null unique-refs)
	(progn
	  (message "No unique references to look up keys for.")
	  (setq tlon-bib--extract-replace-state nil)) ; Clean up state
      (let* ((references-block (mapconcat #'identity unique-refs "\n"))
	     (prompt (format tlon-bib-get-bibkeys-batch-prompt references-block db-string)))
	;; Make the single batch request
	(tlon-make-gptel-request prompt nil #'tlon-bib--extracted-batch-bibkey-result-handler nil t)))))

(defun tlon-bib--extracted-batch-bibkey-result-handler (response info)
  "Callback to handle the result of batch bibkey lookup for extracted references.
Parses the newline-separated keys, populates the key-map, and triggers
replacements. RESPONSE is the AI's response, INFO is the response info."
  (let* ((state tlon-bib--extract-replace-state)
	 (unique-refs (plist-get state :unique-references))
	 (key-map (plist-get state :key-map))
	 (num-references (length unique-refs)))
    (when-let ((returned-keys (tlon-bib--parse-batch-keys
			       response info num-references
			       'tlon-bib--extract-replace-state)))
      (dotimes (i num-references)
	(puthash (nth i unique-refs) (nth i returned-keys) key-map))
      (message "All keys fetched via batch request. Applying replacements...")
      (tlon-bib--apply-extracted-reference-replacements))))

(defun tlon-bib--apply-extracted-reference-replacements ()
  "Apply the BibTeX key replacements in the source buffer for extracted references."
  (unless tlon-bib--extract-replace-state
    (user-error "State lost, likely due to previous error. Aborting"))
  (let* ((state tlon-bib--extract-replace-state)
	 (source-buffer (plist-get state :source-buffer))
	 (ref-positions (plist-get state :reference-positions))
	 (key-map (plist-get state :key-map))
	 (replacements '())
	 (not-found-count 0)
	 (errors-count 0))
    ;; Build replacement triples, filtering out errors
    (dolist (pos-entry ref-positions)
      (let* ((ref-string (car pos-entry))
	     (positions (cdr pos-entry))
	     (key (gethash ref-string key-map "ERROR_AI")))
	(cond
	 ((string= key "NOT_FOUND") (cl-incf not-found-count))
	 ((string= key "ERROR_AI") (cl-incf errors-count))
	 (t (dolist (pos positions)
	      (push (list (car pos) (cdr pos) key) replacements))))))
    (pcase-let ((`(,made . ,_)
		 (tlon-bib--apply-replacements-in-buffer
		  source-buffer replacements 'tlon-bib--extract-replace-state)))
      (when made
	(message "Reference replacement complete. Replaced %d instance(s). Skipped %d (key not found), %d (AI error)."
		 made not-found-count errors-count)))))

;;;;;; Citation Replacement (AI Agent)

(defun tlon-bib--replace-citations-in-file (file &optional done-callback)
  "Replace citations in FILE with <Cite> tags using the AI agent.
When DONE-CALLBACK is non-nil, call it with two arguments (FILE OK).
OK is non-nil when the request finishes without error (i.e., when we receive a
non-nil response)."
  (let* ((org-file-p (string-suffix-p ".org" file t))
	 (examples (tlon-bib-get-citation-replacement-prompt-examples org-file-p))
	 (prompt-template (apply #'format tlon-bib-replace-citations-prompt examples))
	 (prompt (format prompt-template file
			 ;; return file contents
			 (with-temp-buffer
			   (insert-file-contents file)
			   (buffer-string))))
	 (tools '("search_bibliography" "fetch_markdown" "brave_web_search" "edit_file" "apply_diff" "replace_file_contents"))
	 (callback
	  (lambda (response info)
	    (tlon-bib-replace-citations-callback response info)
	    (when done-callback
	      (funcall done-callback file (not (null response)))))))
    (unless (file-exists-p file)
      (user-error "File does not exist: %s" file))
    (message "Requesting AI to process citations in %s..." (file-name-nondirectory file))
    (tlon-make-gptel-request prompt nil callback
			     tlon-bib-replace-citations-model t nil tools nil '("brave-search" "fetch"))))

(declare-function dired-get-marked-files "dired")
;;;###autoload
(defun tlon-bib-replace-citations-in-file (&optional file)
  "Use AI to find and replace bibliographic citations with citation tags.
When called from Dired with marked files, process all marked files.

When called from a buffer visiting a file with an active region, process the
current file (the agent will still see the full file contents).

Otherwise, prompt for a file.

FILE, when non-nil, is processed directly."
  (interactive)
  (let ((files
	 (cond
	  (file (list file))
	  ((and (derived-mode-p 'dired-mode) (fboundp 'dired-get-marked-files))
	   (dired-get-marked-files nil nil))
	  ((region-active-p)
	   (list (or (buffer-file-name) (user-error "Buffer is not visiting a file"))))
	  (t
	   (list (read-file-name "File to process: " nil nil nil
				 (file-relative-name (buffer-file-name) default-directory)))))))
    (tlon-bib--replace-citations-in-files files "file")))

(defun tlon-bib-get-citation-replacement-prompt-examples (org)
  "Return a list of examples for replacing citations.
If ORG is non-nil, return a list of Org-mode citation replacement examples."
  (mapcar (lambda (cons)
	    (funcall (if org #'cdr #'car) cons))
	  tlon-bib-replace-citations-prompt-examples))

(defun tlon-bib-replace-citations-callback (response info)
  "Callback for `tlon-bib-replace-citations-in-file'.
RESPONSE is the AI's response, INFO is the response info.
This function primarily exists to confirm that the AI agent has finished its
task, as the file modifications are expected to be done via tools."
  (unless response
    (tlon-ai-callback-fail info)))

;;;###autoload
(defun tlon-bib-replace-citations-in-org-files-in-directory (directory)
  "Run `tlon-bib-replace-citations-in-file' on each .org file in DIRECTORY.
Files are processed in non-recursive batches of size
`tlon-bib-replace-citations-max-concurrent'. The next batch is started only
after all requests in the current batch have finished."
  (interactive "DDirectory: ")
  (let* ((directory (file-name-as-directory (expand-file-name directory)))
	 (files (directory-files directory t "\\.org\\'")))
    (unless files
      (user-error "No .org files found in %s" directory))
    (tlon-bib--replace-citations-in-files files "org file")))

;;;###autoload
(defun tlon-bib-add-missing-citations ()
  "Use AI to add missing citations in a file to the bibliography.
This command prompts for a file and then instructs an AI agent to find all
citations enclosed in `{!` and `!}`. For each one, it uses the `add_bib_entry`
tool to add an entry to `tlon-file-fluid`."
  (interactive)
  (let* ((file (if (region-active-p)
		   (buffer-file-name)
		 (read-file-name "File to process: " nil nil nil
				 (file-relative-name (buffer-file-name) default-directory))))
	 (prompt (format tlon-bib-add-missing-citations-prompt
			 tlon-file-fluid
			 file
			 (if (region-active-p)
			     (buffer-substring-no-properties (region-beginning) (region-end))
			   (with-temp-buffer
			     (insert-file-contents file)
			     (buffer-string)))))
	 (tools '("add_bib_entry" "search" "edit_file" "apply_diff" "replace_file_contents")))
    (unless (file-exists-p file)
      (user-error "File does not exist: %s" file))
    (message "Requesting AI to add missing citations from %s..." (file-name-nondirectory file))
    (tlon-make-gptel-request prompt nil #'tlon-bib-add-missing-citations-callback tlon-bib-add-missing-citations-model t nil tools)))

(defun tlon-bib-add-missing-citations-callback (response info)
  "Callback for `tlon-bib-add-missing-citations'.
RESPONSE is the AI's response, INFO is the response info."
  (if response
      (message "AI agent finished processing missing citations.")
    (tlon-ai-callback-fail info)))

;;;;;; Model selection

(transient-define-infix tlon-bib-infix-select-replace-citations-model ()
  "AI model to use for replacing citations.
If nil, use the default model."
  :class 'tlon-model-selection-infix
  :variable 'tlon-bib-replace-citations-model)

(transient-define-infix tlon-bib-infix-select-add-missing-citations-model ()
  "AI model to use for adding missing citations.
If nil, use the default model."
  :class 'tlon-model-selection-infix
  :variable 'tlon-bib-add-missing-citations-model)

;;;;; Menu

;;;###autoload (autoload 'tlon-bib-menu "tlon-bib" nil t)
(transient-define-prefix tlon-bib-menu ()
  "Menu for `tex' functions."
  :info-manual "(tlon-bib)"
  [["Markdown"
    "URLs missing from database"
    ("m f" "Find in file"                            tlon-prompt-to-add-missing-urls)
    ""
    "Convert to `Cite'"
    ("m b" "Convert bibliography"                    tlon-convert-bibliography-to-cite)
    ("m l" "Convert links"                           tlon-convert-links-to-cite)
    ""
    "Check"
    ("m c" "Check BibTeX keys"                       tlon-bib-check-bibkeys)
    ""
    "AI"
    ("m r" "Replace citations in file(s)"            tlon-bib-replace-citations-in-file)
    ("m R" "Replace citations in dir"                tlon-bib-replace-citations-in-org-files-in-directory)
    ("m a" "Add missing citations"                   tlon-bib-add-missing-citations)
    ""
    "AI Models"
    ("m -r" "Replace citations"                      tlon-bib-infix-select-replace-citations-model)
    ("m -a" "Add missing citations"                  tlon-bib-infix-select-add-missing-citations-model)]
   ["Ebib"
    ("e a" "Fetch abstract"                          tlon-fetch-and-set-abstract)
    ("e c" "Create translation entry"                tlon-create-bibtex-translation)
    ("e u" "Populate URL"                            tlon-bib-populate-url-field)
    ("e U" "Populate URL in dir"                     tlon-bib-populate-url-fields-in-language)
    ("e J" "Populate journaltitle in dir"            tlon-bib-populate-journaltitle-fields-in-language)]
   ["BibTeX"
    "Report"
    ("b g" "Generate"                                tlon-bib-entries-report)
    ("b x" "Add to not needing abstract"             tlon-bib-add-to-excluded-keys)
    ""
    "Move"
    ("b t" "Move this entry to Tlön database"        tlon-move-entry-to-fluid)
    ("b s" "Move all entries to stable"              tlon-move-all-fluid-entries-to-stable)
    ""
    "Remove"
    ("b d" "Remove URLs when DOI present"            tlon-bib-remove-url-fields-with-doi)
    ("b i" "Remove URLs when ISBN present"           tlon-bib-remove-url-fields-with-isbn)
    ""
    "Modify"
    ("b :" "Swap colon character in title"           tlon-bib-swap-colon-in-title)]])

;;;###autoload
(defun tlon-bib-create-entry-from-markdown ()
  "Create a BibTeX entry for the Markdown file at point from YAML metadata.
The entry is written to `tlon-file-db'. The following fields are populated when
available: title, author (from authors), translator (from translators),
langid (from repo language), date, translation (from original_key). Then the URL
is populated using `tlon-bib-populate-url-field'."
  (interactive)
  (unless (derived-mode-p 'markdown-mode)
    (user-error "Not in a Markdown buffer"))
  (let* ((file (or (buffer-file-name) (user-error "Buffer is not visiting a file")))
         (title (tlon-yaml-get-key "title" file))
         (type (or (tlon-yaml-get-key "type" file) "online"))
         (authors (let ((lst (tlon-yaml-get-list "authors" file)))
                    (tlon-bib--join-names (mapcar #'tlon-bib--reverse-name lst))))
         (translators (let ((lst (tlon-yaml-get-list "translators" file)))
                        (tlon-bib--join-names (mapcar #'tlon-bib--reverse-name lst))))
         (date (tlon-yaml-get-key "date" file))
         (date-iso (tlon-bib--date-iso date))
         (original-key (tlon-yaml-get-key "original_key" file))
         (repo (tlon-get-repo-from-file file t))
         (lang-code (tlon-repo-lookup :language :dir repo))
         (langid (and lang-code
                      (tlon-lookup tlon-languages-properties :standard :code lang-code))))
    (unless title (user-error "YAML field `title' is required"))
    (unless original-key
      (user-error "YAML field `original_key' is required"))
    (let* ((suffix (capitalize lang-code))
           (key (concat original-key suffix))
           (entry-type (downcase (or type "online")))
           (target-file tlon-file-db))
      (with-current-buffer (find-file-noselect target-file)
        (bibtex-mode)
        (widen)
        (goto-char (point-min))
        (when (bibtex-search-entry key)
          (user-error "BibTeX key `%s' already exists in %s"
                      key (file-name-nondirectory target-file)))
        (goto-char (point-max))
        (delete-blank-lines)
        (unless (bolp) (insert "\n"))
        (insert "\n")
        (insert (format "@%s{%s,\n}\n" entry-type key))
        (bibtex-search-entry key)
        (bibtex-narrow-to-entry)
        (when title (bibtex-extras-add-or-update-field "title" (tlon-bib-remove-braces title)))
        (when authors (bibtex-extras-add-or-update-field "author" authors))
        (when translators (bibtex-extras-add-or-update-field "translator" translators))
        (when langid (bibtex-extras-add-or-update-field "langid" langid))
        (when date-iso (bibtex-extras-add-or-update-field "date" date-iso))
        (when original-key (bibtex-extras-add-or-update-field "translation" original-key))
        (tlon-add-or-update-tlon-field)
        (bibtex-clean-entry)
        (widen)
        (save-buffer)
        ;; Populate URL based on repo/language/slug rules
        (bibtex-search-entry key)
        (tlon-bib-populate-url-field)
        (save-buffer))
      (message "Created BibTeX entry `%s' in %s"
               key (file-name-nondirectory tlon-file-db))
      key)))

;;;###autoload
(defun tlon-bib-create-entries-in-dir (&optional dir)
  "Create BibTeX entries for all Markdown files in DIR from YAML metadata.
When DIR is nil, use `default-directory'. Process files in DIR non‑recursively
whose names end with .md or .markdown. For each file, open it and call
`tlon-bib-create-entry-from-markdown'. Continue on errors and report a summary."
  (interactive)
  (let* ((dir (file-name-as-directory (or dir default-directory)))
         (files (cl-remove-if-not
                 #'file-regular-p
                 (append (directory-files dir t "\\.md\\'")
                         (directory-files dir t "\\.markdown\\'"))))
         (created 0)
         (skipped 0)
         (failed 0)
         (failed-items '()))
    (dolist (file files)
      (message "Processing %s..." (file-name-nondirectory file))
      (condition-case err
          (with-current-buffer (find-file-noselect file)
            (if (derived-mode-p 'markdown-mode)
                (progn
                  (tlon-bib-create-entry-from-markdown)
                  (setq created (1+ created)))
              (setq skipped (1+ skipped))))
        (error
         (setq failed (1+ failed))
         (push (file-name-nondirectory file) failed-items)
         (message "Error processing %s: %s"
                  (file-name-nondirectory file)
                  (error-message-string err)))))
    (let ((summary (format "Processed %d files: %d created, %d skipped (non-markdown), %d errors"
                           (length files) created skipped failed)))
      (if (> failed 0)
          (message "%s. Errors in: %s" summary (mapconcat #'identity (nreverse failed-items) ", "))
        (message "%s" summary)))))

;; Helpers (intentionally placed after the caller, per conventions)

(declare-function tlon-yaml-get-key "tlon-yaml")
(declare-function tlon-yaml-get-key-values "tlon-yaml")
(declare-function tlon-yaml-get-list "tlon-yaml")
(declare-function tlon-get-repo-from-file "tlon-core")
(declare-function tlon-get-value-in-entry "tlon-core")
(declare-function bib-reverse-first-last-name "bibtex-extras")


(defun tlon-bib--join-names (names)
  "Join NAMES with \" and \" for BibLaTeX author-like fields."
  (when (and names
             (seq-some (lambda (s)
                         (and (stringp s)
                              (not (string-empty-p (string-trim s)))))
                       names))
    (mapconcat (lambda (s) (string-trim (or s ""))) names " and ")))

(defun tlon-bib--reverse-name (name)
  "Return NAME in \"Last, First …\" form when appropriate.
If NAME already contains a comma or has a single token, return it
unchanged. Otherwise, move the last whitespace-delimited token to
the front and insert a comma."
  (let* ((name (string-trim (or name ""))))
    (cond
     ((or (string-empty-p name)
          (string-match-p "," name))
      name)
     (t
      (let* ((parts (split-string name "[ \t]+" t))
             (last  (car (last parts)))
             (first (string-join (butlast parts) " ")))
        (if (and first (not (string-empty-p first)))
            (format "%s, %s" last first)
          last))))))

(defun tlon-bib--date-year (date)
  "Extract 4-digit YEAR from DATE string."
  (when (and (stringp date) (string-match "\\`\\([0-9]\\{4\\}\\)" date))
    (match-string 1 date)))

(defun tlon-bib--date-iso (date)
  "Normalize DATE to YYYY-MM-DD when possible.
If DATE has a time component (e.g., YYYY-MM-DDTHH:MM:SS), strip it."
  (cond
   ((and (stringp date)
         (string-match "\\`\\([0-9]\\{4\\}\\)-\\([0-9]\\{2\\}\\)-\\([0-9]\\{2\\}\\)" date))
    (format "%s-%s-%s" (match-string 1 date) (match-string 2 date) (match-string 3 date)))
   ((tlon-bib--date-year date) (format "%s-01-01" (tlon-bib--date-year date)))
   (t nil)))

(provide 'tlon-bib)
;;; tlon-bib.el ends here

;; Local Variables:
;; End:
