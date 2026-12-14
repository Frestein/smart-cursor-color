;;; deps.el --- Install dependencies for static checks -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Make `package-lint' available to check.el.  When it is already on
;; the load path, for example from a local package directory, nothing
;; is downloaded, so `make check' works offline.

;;; Code:

(unless (require 'package-lint nil t)
  (require 'package)
  (add-to-list 'package-archives
               '("melpa" . "https://melpa.org/packages/") t)
  (package-initialize)
  (unless (package-installed-p 'package-lint)
    (package-refresh-contents)
    (package-install 'package-lint)))

;;; deps.el ends here
