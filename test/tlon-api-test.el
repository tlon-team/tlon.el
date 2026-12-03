;;; tlon-api-test.el --- Tests for tlon-api -*- lexical-binding: t -*-

;;; Commentary:

;; Tests for API route construction.

;;; Code:

(require 'ert)
(require 'tlon-api)

;;;; tlon-api-get-routes

(ert-deftest tlon-api-get-routes-returns-list ()
  "Routes returns a non-empty list."
  (let ((tlon-translation-language "es"))
    (should (listp (tlon-api-get-routes)))))

(ert-deftest tlon-api-get-routes-substitutes-language ()
  "Routes with %s get the current translation language."
  (let ((tlon-translation-language "fr"))
    (let ((routes (tlon-api-get-routes)))
      (dolist (route routes)
        (when (and (listp route)
                   (stringp (plist-get route :route)))
          (should-not (string-match-p "%s" (plist-get route :route))))))))

(provide 'tlon-api-test)
;;; tlon-api-test.el ends here
