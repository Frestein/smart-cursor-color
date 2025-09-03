;;; smart-cursor-color.el --- Change cursor color dynamically
;;
;; Filename: smart-cursor-color.el
;; Description: Change cursor color dynamically at cursor or pointer.
;; Author: 7696122
;; Maintainer: 7696122
;; Created: Thu Oct 31 21:33:34 2013 (+0900)
;; Version: 0.0.7
;; Package-Requires: ((emacs "24.3"))
;; Last-Updated: Tue Apr 29 22:35:48 2014 (+0900)
;;           By: 7696122
;;     Update #: 403
;; URL: https://github.com/7696122/smart-cursor-color/
;; Doc URL: http://7696122.github.io/smart-cursor-color/
;; Keywords: cursor, color, face
;; Compatibility: GNU Emacs: 24.3+
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;; Commentary:
;;
;; Quickstart
;;
;; To make the mode enabled every time Emacs starts, add the following
;; to Emacs initialisation file (~/.emacs or ~/.emacs.d/init.el):
;;
;; If installed from melpa.
;;       (smart-cursor-color-mode 1)
;;
;; If installed manually,
;;       (add-to-list 'load-path "path-to-installed-directory")
;;       (require 'smart-cursor-color)
;;       (smart-cursor-color-mode 1)
;;
;; When hl-line-mode is on,
;; smart-cursor-color-mode is not work.
;; So must turn off hl-line-mode.
;;       (hl-line-mode -1)
;;
;; But when global-hl-line-mode is on,
;; smart-cursor-color-mode is work.
;;       (global-hl-line-mode 1)
;;       (smart-cursor-color-mode 1)
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;; Change Log:
;;
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; This program is free software; you can redistribute it and/or
;; modify it under the terms of the GNU General Public License as
;; published by the Free Software Foundation; either version 3, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program; see the file COPYING.  If not, write to
;; the Free Software Foundation, Inc., 51 Franklin Street, Fifth
;; Floor, Boston, MA 02110-1301, USA.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;; Code:

(require 'cl-lib)

(defgroup smart-cursor-color nil
  "Dynamically change cursor color to match foreground at point."
  :group 'cursor)

(defcustom scc--ignore-modes '(org-agenda-mode)
  "List of major modes in which cursor color should not be changed."
  :type '(repeat symbol)
  :group 'smart-cursor-color)

(defvar scc--last-cursor-color nil
  "Current cursor color for smart-cursor-color-mode.")

(defvar scc--default-cursor-color nil
  "Default cursor color. When picked foreground color is nil, use this.")

(defvar scc--saved-cursor-color nil
  "Saved cursor color. When turning off smart-cursor-color-mode, restore original cursor color.")

(defvar scc--last-cursor-position nil
  "Last position where cursor color was updated.")

(defvar scc--last-redraw-time 0
  "Time (float, `float-time') when cursor was last forced to redraw.")

;; Safe face foreground retrieval
(defun scc--face-foreground-safe (face)
  "Return FACE foreground color string or nil. Errors are caught."
  (when (and (symbolp face) (facep face))
    (condition-case nil
        (let ((c (face-foreground face nil t)))
          (unless (eq c 'unspecified) c))
      (error nil))))

(defun scc--foreground-at-point ()
  "Return a sensible foreground color at point, falling back to 'default."
  (let* ((face-prop (get-text-property (point) 'face))
         fg)
    (cond
     ((listp face-prop)
      (setq fg
            (cl-loop for f in face-prop
                     for color = (scc--face-foreground-safe f)
                     when color return color)))
     ((symbolp face-prop)
      (setq fg (scc--face-foreground-safe face-prop))))
    (unless (and fg (not (eq fg 'unspecified)))
      (setq fg (scc--face-foreground-safe 'default)))
    fg))

(defun scc--set-cursor-color-optimized ()
  "Set cursor color to match foreground at point and ensure redraw in GUI Emacs.
Ignores `scc--ignore-modes'. Rate-limited to avoid loops."
  (condition-case nil
      (unless (member major-mode scc--ignore-modes)
        (let ((pos (point)))
          (when (not (equal pos scc--last-cursor-position))
            (setq scc--last-cursor-position pos)
            (let ((fg (scc--foreground-at-point)))
              (when (and fg (stringp fg) (not (eq fg 'unspecified)))
                (let ((now (float-time)))
                  (when (> (- now scc--last-redraw-time) 0.03)
                    (setq scc--last-redraw-time now)
                    (setq scc--last-cursor-color fg)
                    (set-cursor-color fg)
                    (sit-for 0)
                    (redisplay))))))))
    (error nil)))

(defun scc--update-in-selected-window ()
  "Run `scc--set-cursor-color-optimized' in the currently selected window and redraw it."
  (let ((win (selected-window)))
    (when (window-live-p win)
      (with-selected-window win
        (scc--set-cursor-color-optimized))
      (sit-for 0)
      (when (window-live-p win)
        (with-selected-window win (redisplay))))))

(defun scc--on-window-selection-change (&rest _)
  "Wrapper for window selection change to update cursor color."
  (scc--update-in-selected-window))

(defun scc--fix-global-hl-line-mode ()
  "Re-enable smart-cursor-color-mode if global-hl-line-mode toggled."
  (when (and (bound-and-true-p global-hl-line-mode)
             (bound-and-true-p smart-cursor-color-mode))
    (smart-cursor-color-mode -1)
    (smart-cursor-color-mode +1)))

(add-hook 'global-hl-line-mode-hook #'scc--fix-global-hl-line-mode)

;;;###autoload
(define-minor-mode smart-cursor-color-mode
  "Dynamically change cursor color to match the foreground color at point.
This is a global minor mode."
  :lighter " scc" :global t :group 'smart-cursor-color
  (if smart-cursor-color-mode
      (progn
        (setq scc--default-cursor-color
              (or (frame-parameter nil 'foreground-color) "black"))
        (setq scc--saved-cursor-color
              (or (frame-parameter nil 'cursor-color) "black"))
        (setq scc--last-cursor-position nil)
        (setq scc--last-cursor-color scc--saved-cursor-color)
        (add-hook 'post-command-hook #'scc--set-cursor-color-optimized)
        (let ((win (selected-window)))
          (when (window-live-p win)
            (with-selected-window win
              (scc--set-cursor-color-optimized)))))
    (progn
      (remove-hook 'post-command-hook #'scc--set-cursor-color-optimized)
      (setq scc--last-cursor-position nil)
      (when (and scc--saved-cursor-color (stringp scc--saved-cursor-color)
                 (not (equal (frame-parameter nil 'cursor-color) scc--saved-cursor-color)))
        (set-cursor-color scc--saved-cursor-color)))))

;;;###autoload
(defun turn-on-smart-cursor-color ()
  "Unconditionally turn on `smart-cursor-color-mode'."
  (interactive)
  (smart-cursor-color-mode +1))

;;;###autoload
(defun turn-off-smart-cursor-color ()
  "Unconditionally turn off `smart-cursor-color-mode'."
  (interactive)
  (smart-cursor-color-mode -1))

(provide 'smart-cursor-color)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; smart-cursor-color.el ends here
