;;; tlon-repos-test.el --- Tests for tlon-repos -*- lexical-binding: t -*-

;;; Commentary:

;; Tests for reporting failures of the unattended issue pull.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'tlon-repos)

(defmacro tlon-repos-test--with-failing-pull (reported &rest body)
  "Run BODY with two repositories whose first pull fails.
Failures passed to `tlon-failure-functions' are pushed onto REPORTED."
  (declare (indent 1))
  `(let ((,reported nil)
         (tlon-failure-functions nil))
     (add-hook 'tlon-failure-functions
               (lambda (job err)
                 (push (cons job (error-message-string err)) ,reported)))
     (cl-letf (((symbol-function 'tlon-repo-lookup-all)
                (lambda (_key) '("/tmp/repo-a/" "/tmp/repo-b/")))
               ((symbol-function 'tlon-repo-lookup)
                (lambda (_key _prop dir)
                  (file-name-nondirectory (directory-file-name dir))))
               ((symbol-function 'forge-get-repository)
                (lambda (&rest _)
                  (if (string-match-p "repo-a" default-directory) 'a 'b)))
               ((symbol-function 'forge--pull)
                (lambda (repo &rest _) (when (eq repo 'a) (error "Pull failed"))))
               ((symbol-function 'message) #'ignore))
       ,@body)))

(ert-deftest tlon-repos-test-pull-all-reports-failure-when-unattended ()
  "A pull that fails in a timer run is passed to `tlon-failure-functions'."
  (tlon-repos-test--with-failing-pull reported
    (tlon-pull-issues-in-all-repos)
    (should (equal (length reported) 1))
    (should (eq (caar reported) 'tlon-pull-issues-in-all-repos))
    (should (string-match-p "repo-a" (cdar reported)))
    (should (string-match-p "Pull failed" (cdar reported)))))

(ert-deftest tlon-repos-test-pull-all-does-not-report-interactive-run ()
  "A pull that fails in a command run is only messaged."
  (tlon-repos-test--with-failing-pull reported
    (call-interactively #'tlon-pull-issues-in-all-repos)
    (should-not reported)))

(ert-deftest tlon-repos-test-broken-failure-hook-does-not-stop-pull ()
  "An error in a hook function does not stop the remaining repositories."
  (tlon-repos-test--with-failing-pull reported
    (let ((pulled nil))
      (add-hook 'tlon-failure-functions (lambda (&rest _) (error "Hook failed")))
      (cl-letf (((symbol-function 'forge--pull)
                 (lambda (repo &rest _)
                   (push repo pulled)
                   (when (eq repo 'a) (error "Pull failed")))))
        (tlon-pull-issues-in-all-repos))
      (should (equal (sort pulled #'string<) '(a b))))))

(provide 'tlon-repos-test)
;;; tlon-repos-test.el ends here
