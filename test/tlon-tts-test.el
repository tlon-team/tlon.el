;;; tlon-tts-test.el --- Tests for tlon-tts -*- lexical-binding: t -*-

;;; Commentary:

;; Tests for TTS text processing functions: XML escaping, chunk naming,
;; hash table merging, voice state management, and verbal exponents.

;;; Code:

(require 'ert)
(require 'tlon-tts)

;;;; tlon-tts-escape-xml-special-characters-in-text

(ert-deftest tlon-tts-escape-xml-ampersand ()
  "Escape ampersand."
  (should (equal "&amp;" (tlon-tts-escape-xml-special-characters-in-text "&"))))

(ert-deftest tlon-tts-escape-xml-angle-brackets ()
  "Escape angle brackets."
  (should (equal "&lt;tag&gt;"
                 (tlon-tts-escape-xml-special-characters-in-text "<tag>"))))

(ert-deftest tlon-tts-escape-xml-quotes ()
  "Escape double and single quotes."
  (should (equal "&quot;hello&apos;"
                 (tlon-tts-escape-xml-special-characters-in-text "\"hello'"))))

(ert-deftest tlon-tts-escape-xml-mixed ()
  "Escape a string with multiple special characters."
  (should (equal "A &amp; B &lt; C"
                 (tlon-tts-escape-xml-special-characters-in-text "A & B < C"))))

(ert-deftest tlon-tts-escape-xml-no-specials ()
  "Return unchanged string with no special characters."
  (should (equal "plain text" (tlon-tts-escape-xml-special-characters-in-text "plain text"))))

;;;; tlon-tts-get-chunk-name

(ert-deftest tlon-tts-get-chunk-name-basic ()
  "Generate chunk filename with zero-padded number."
  (should (equal "/path/audio-chunk-001.mp3"
                 (tlon-tts-get-chunk-name "/path/audio.mp3" 1))))

(ert-deftest tlon-tts-get-chunk-name-large-number ()
  "Handle large chunk numbers."
  (should (equal "/path/audio-chunk-042.mp3"
                 (tlon-tts-get-chunk-name "/path/audio.mp3" 42))))

(ert-deftest tlon-tts-get-chunk-name-different-extension ()
  "Preserve the original file extension."
  (should (equal "/path/speech-chunk-003.wav"
                 (tlon-tts-get-chunk-name "/path/speech.wav" 3))))

;;;; tlon-tts-get-original-filename

(ert-deftest tlon-tts-get-original-filename-basic ()
  "Remove chunk suffix to recover original filename."
  (should (equal "/path/audio.mp3"
                 (tlon-tts-get-original-filename "/path/audio-chunk-001.mp3"))))

(ert-deftest tlon-tts-get-original-filename-no-chunk ()
  "Return unchanged if no chunk suffix present."
  (should (equal "/path/audio.mp3"
                 (tlon-tts-get-original-filename "/path/audio.mp3"))))

(ert-deftest tlon-tts-get-original-filename-round-trip ()
  "Round-trip: chunk name -> original should yield original."
  (let ((original "/path/speech.wav"))
    (should (equal original
                   (tlon-tts-get-original-filename
                    (tlon-tts-get-chunk-name original 5))))))

;;;; tlon-tts--hash-table-merge

(ert-deftest tlon-tts-hash-table-merge-basic ()
  "Merge two hash tables."
  (let ((base (make-hash-table :test 'equal))
        (overrides (make-hash-table :test 'equal)))
    (puthash "a" 1 base)
    (puthash "b" 2 base)
    (puthash "b" 20 overrides)
    (puthash "c" 3 overrides)
    (let ((result (tlon-tts--hash-table-merge base overrides)))
      (should (equal 1 (gethash "a" result)))
      (should (equal 20 (gethash "b" result)))
      (should (equal 3 (gethash "c" result))))))

(ert-deftest tlon-tts-hash-table-merge-nil-base ()
  "Merge with nil base."
  (let ((overrides (make-hash-table :test 'equal)))
    (puthash "x" 1 overrides)
    (let ((result (tlon-tts--hash-table-merge nil overrides)))
      (should (equal 1 (gethash "x" result))))))

(ert-deftest tlon-tts-hash-table-merge-nil-overrides ()
  "Merge with nil overrides."
  (let ((base (make-hash-table :test 'equal)))
    (puthash "x" 1 base)
    (let ((result (tlon-tts--hash-table-merge base nil)))
      (should (equal 1 (gethash "x" result))))))

(ert-deftest tlon-tts-hash-table-merge-both-nil ()
  "Merge two nil arguments returns empty hash table."
  (let ((result (tlon-tts--hash-table-merge nil nil)))
    (should (hash-table-p result))
    (should (= 0 (hash-table-count result)))))

;;;; tlon-tts--update-voice-state

(ert-deftest tlon-tts-update-voice-state-at-change-point ()
  "When begin equals the voice change position, switch voice."
  (let ((result (tlon-tts--update-voice-state 100 100 "new-voice" "old-voice"
                                               '((100 . "new-voice") (200 . "other")))))
    (should (equal "new-voice" (car result)))
    (should (equal '((200 . "other")) (cdr result)))))

(ert-deftest tlon-tts-update-voice-state-not-at-change-point ()
  "When begin is not at the voice change position, keep current voice."
  (let ((result (tlon-tts--update-voice-state 50 100 "new-voice" "old-voice"
                                               '((100 . "new-voice")))))
    (should (equal "old-voice" (car result)))
    (should (equal '((100 . "new-voice")) (cdr result)))))

;;;; tlon-tts--parse-elevenlabs-request-id

(ert-deftest tlon-tts-parse-elevenlabs-request-id-found ()
  "Extract request-id from curl headers."
  (let ((output "HTTP/2 200\ncontent-type: audio/mpeg\nrequest-id: abc-123-def\n\n"))
    (should (equal "abc-123-def"
                   (tlon-tts--parse-elevenlabs-request-id output)))))

(ert-deftest tlon-tts-parse-elevenlabs-request-id-not-found ()
  "Return nil when no request-id header."
  (let ((output "HTTP/2 200\ncontent-type: audio/mpeg\n\n"))
    (should (null (tlon-tts--parse-elevenlabs-request-id output)))))

;;;; tlon-tts-get-irregular-verbal-exponent

(ert-deftest tlon-tts-get-irregular-verbal-exponent-known ()
  "Return the irregular verbal form when available."
  (when (and (boundp 'tlon-tts-irregular-exponents)
             tlon-tts-irregular-exponents)
    (let* ((first-entry (car tlon-tts-irregular-exponents))
           (exponent (car first-entry))
           (inner (cdr first-entry))
           (lang (caar inner))
           (expected (cdar inner)))
      (should (equal expected
                     (tlon-tts-get-irregular-verbal-exponent exponent lang))))))

(ert-deftest tlon-tts-get-irregular-verbal-exponent-unknown ()
  "Return nil for an unknown exponent."
  (should (null (tlon-tts-get-irregular-verbal-exponent "99999" "es"))))

;;;; tlon-tts-get-regular-verbal-exponent

(ert-deftest tlon-tts-get-regular-verbal-exponent-basic ()
  "Format exponent using the regular pattern."
  (when (and (boundp 'tlon-tts-regular-exponent-pattern)
             tlon-tts-regular-exponent-pattern)
    (let* ((lang (caar tlon-tts-regular-exponent-pattern))
           (pattern (cdar tlon-tts-regular-exponent-pattern)))
      (should (equal (format pattern "5")
                     (tlon-tts-get-regular-verbal-exponent "5" lang))))))

;;;; tlon-tts-enclose-in-cue-delimiter

(ert-deftest tlon-tts-enclose-in-cue-delimiter-basic ()
  "Enclose string in cue delimiters."
  (let ((tlon-tts-cue-delimiter "***"))
    (should (equal "***hello***\n"
                   (tlon-tts-enclose-in-cue-delimiter "hello")))))

;;;; tlon-tts-get-verbal-exponent

(ert-deftest tlon-tts-get-verbal-exponent-irregular ()
  "Return irregular form for exponent 2 in English."
  (should (equal "squared" (tlon-tts-get-verbal-exponent 2 "en"))))

(ert-deftest tlon-tts-get-verbal-exponent-irregular-es ()
  "Return irregular form for exponent 3 in Spanish."
  (should (equal "al cubo" (tlon-tts-get-verbal-exponent 3 "es"))))

(ert-deftest tlon-tts-get-verbal-exponent-regular ()
  "Return regular form for exponent 20 in English."
  (should (equal "to the power of 20" (tlon-tts-get-verbal-exponent 20 "en"))))

(ert-deftest tlon-tts-get-verbal-exponent-regular-es ()
  "Return regular form for exponent 20 in Spanish."
  (should (equal "a la 20" (tlon-tts-get-verbal-exponent 20 "es"))))

;;;; tlon-tts-insert-chunk-comments

(defun tlon-tts-test-chunk (begin end number)
  "Return chunk data from BEGIN to END with NUMBER, as `tlon-tts-break-into-chunks' does."
  (let ((chunk (make-list 10 nil)))
    (setf (nth tlon-tts-chunk-index-begin-marker chunk) (copy-marker begin)
	  (nth tlon-tts-chunk-index-end-marker chunk) (copy-marker end)
	  (nth tlon-tts-chunk-index-chunk-number chunk) number)
    chunk))

(ert-deftest tlon-tts-insert-chunk-comments-not-in-chunk-text ()
  "The chunk comments are in the buffer but not in the text sent for each chunk."
  (with-temp-buffer
    (setq-local tlon-tts-staging-buffer-p t)
    (insert "One.\n\nTwo.\n")
    (setq-local tlon-tts-chunks (list (tlon-tts-test-chunk 1 7 1) (tlon-tts-test-chunk 7 12 2)))
    (tlon-tts-insert-chunk-comments)
    (should (string-match-p "<!-- Chunk 1 -->" (buffer-string)))
    (should (string-match-p "<!-- Chunk 2 -->" (buffer-string)))
    (should (equal (mapcar (lambda (chunk)
			     (tlon-tts--get-processed-text-from-markers
			      (nth tlon-tts-chunk-index-begin-marker chunk)
			      (nth tlon-tts-chunk-index-end-marker chunk)))
			   tlon-tts-chunks)
		   '("One." "Two.")))))

;;;; tlon-tts-resolve-elevenlabs-voice

(ert-deftest tlon-tts-resolve-elevenlabs-voice-by-name-or-id ()
  "A voice is found by name or by ID; an unknown one is an error."
  (should (equal (tlon-tts-resolve-elevenlabs-voice "Hades") "y3uxYtdWYpmzg8Wwx2k3"))
  (should (equal (tlon-tts-resolve-elevenlabs-voice "y3uxYtdWYpmzg8Wwx2k3") "y3uxYtdWYpmzg8Wwx2k3"))
  (should-error (tlon-tts-resolve-elevenlabs-voice "Nobody") :type 'user-error))

;;;; tlon-tts-define-payload-parts

(ert-deftest tlon-tts-define-payload-parts-uses-documented-context-names ()
  "Neighbouring text and request IDs go in the parameters ElevenLabs documents."
  (let* ((tlon-elevenlabs-attach-dictionaries nil)
	 (tlon-elevenlabs-model "eleven_multilingual_v2")
	 (parts (tlon-tts-define-payload-parts "B" "A" "C" "id-a" "id-c" t)))
    (should (equal (alist-get "previous_text" parts nil nil #'equal) "A"))
    (should (equal (alist-get "next_text" parts nil nil #'equal) "C"))
    (should (equal (alist-get "previous_request_ids" parts nil nil #'equal) '("id-a")))
    (should (equal (alist-get "next_request_ids" parts nil nil #'equal) '("id-c")))
    (dolist (undocumented '("before_text" "after_text" "stitch_audio"))
      (should-not (assoc undocumented parts)))
    (should (equal (json-read-from-string (json-encode parts))
		   '((text . "B") (model_id . "eleven_multilingual_v2") (previous_text . "A")
		     (next_text . "C") (previous_request_ids . ["id-a"]) (next_request_ids . ["id-c"]))))))

(ert-deftest tlon-tts-define-payload-parts-without-context ()
  "Without context, only the text and model are sent."
  (let ((tlon-elevenlabs-attach-dictionaries nil))
    (should (equal (mapcar #'car (tlon-tts-define-payload-parts "B" "A" "C" "id-a" "id-c" nil))
		   '("text" "model_id")))))

;;;; tlon-tts-process-numbered-paragraphs

(ert-deftest tlon-tts-process-numbered-paragraphs-spells-out-numbers ()
  "Numbers that begin paragraphs or list items are spelled out; others are not."
  (let (requested)
    (cl-letf (((symbol-function 'tlon-tts-get-current-language) (lambda () "es"))
	      ((symbol-function 'tlon-bib-call-uqbar-tools)
	       (lambda (_failure &rest args)
		 (setq requested (flatten-list args))
		 (let ((words (make-hash-table :test #'equal)))
		   (dolist (pair '(("1" . "uno") ("2" . "dos") ("21" . "veintiuno")))
		     (puthash (car pair) (cdr pair) words))
		   words))))
      (with-temp-buffer
	(insert "1\\. Primero.\n\nTexto que acaba en el año\n2020. Sigue.\n\n"
		"21\\. Otro.\n\nUna lista:\n1. Lista\n    1.  Anidada\n   - Viñeta\n2. Lista\n")
	(tlon-tts-process-numbered-paragraphs)
	(should (equal (buffer-string)
		       (concat "Uno. Primero.\n\nTexto que acaba en el año\n2020. Sigue.\n\n"
			       "Veintiuno. Otro.\n\nUna lista:\nUno. Lista\n    Uno. Anidada\n"
			       "   - Viñeta\nDos. Lista\n")))
	(should (equal (sort (cdr (member "es" requested)) #'string<)
		       '("1" "2" "21")))))))

;;;; tlon-tts-end-paragraphs-with-period

(ert-deftest tlon-tts-end-paragraphs-with-period-all-kinds ()
  "Every paragraph, heading and list item ends with a period, once."
  (with-temp-buffer
    (markdown-mode)
    (insert "Sección. Un título\n\nDos estrategias:\n\n- Primera, como Apollo\n"
	    "- Segunda (de nuevo)\n- Tercera.\n\n¿Una pregunta?\n\n«Una cita»\n\n"
	    "<break time=\"0.8s\" />\n\nUna voz <voice name=\"x\">aparte</voice>\n")
    (tlon-tts-end-paragraphs-with-period)
    (should (equal (buffer-string)
		   (concat "Sección. Un título.\n\nDos estrategias.\n\n- Primera, como Apollo.\n"
			   "- Segunda (de nuevo).\n- Tercera.\n\n¿Una pregunta?\n\n«Una cita».\n\n"
			   "<break time=\"0.8s\" />\n\nUna voz <voice name=\"x\">aparte.</voice>\n")))))

;;;; tlon-tts-remove-markdown-escapes

(ert-deftest tlon-tts-remove-markdown-escapes-keeps-the-character ()
  "Backslashes before punctuation are removed; the punctuation stays."
  (with-temp-buffer
    (insert "16 \\* 0,2, \\~130, \\_\\_, a\\\\b, C:\\Users")
    (tlon-tts-remove-markdown-escapes)
    (should (equal (buffer-string) "16 * 0,2, ~130, __, a\\b, C:\\Users"))))

(provide 'tlon-tts-test)
;;; tlon-tts-test.el ends here
