;;; check.el --- Run package-lint and checkdoc on the current file -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Load after visiting a Lisp file to run static checks on it.  Exits
;; with an error when something is reported.

;;; Code:

(require 'checkdoc)
(require 'package-lint)

(defun check--checkdoc-warnings ()
  "Return checkdoc diagnostics for the current buffer, or nil."
  (let ((checkdoc-diagnostic-buffer "*Checkdoc*")
        (diagnostics nil))
    (checkdoc-current-buffer t)
    (when (get-buffer checkdoc-diagnostic-buffer)
      (with-current-buffer checkdoc-diagnostic-buffer
        (let ((content (buffer-string)))
          ;; The buffer always contains a "*** FILE: checkdoc..." header,
          ;; so treat only numbered diagnostics as failures.
          (when (string-match-p "^[^[:space:]\n*][^\n]*:[0-9]+:" content)
            (setq diagnostics content))))
      (kill-buffer checkdoc-diagnostic-buffer))
    diagnostics))

(let ((file (or buffer-file-name (buffer-name)))
      (lint-warnings (unless (getenv "CHECK_NO_PACKAGE_LINT")
                       (package-lint-buffer)))
      (checkdoc-warnings (check--checkdoc-warnings))
      (failed nil))
  (dolist (warning lint-warnings)
    (setq failed t)
    (message "%s:%d:%d: %s: %s" file
             (nth 0 warning) (nth 1 warning)
             (nth 2 warning) (nth 3 warning)))
  (when checkdoc-warnings
    (setq failed t)
    (message "%s" checkdoc-warnings))
  (if failed
      (error "Checks failed for %s" file)
    (message "%s: OK" file)))

;;; check.el ends here
