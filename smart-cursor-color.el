;;; smart-cursor-color.el --- Change cursor color dynamically -*- lexical-binding: t; -*-
;;
;; Filename: smart-cursor-color.el
;; Description: Change cursor color dynamically at cursor or pointer.
;; Author: 7696122
;; Maintainer: Frestein <frestein@tuta.io>
;; Created: Thu Oct 31 21:33:34 2013 (+0900)
;; Version: 0.1.0
;; Package-Requires: ((emacs "24.3"))
;; URL: https://github.com/7696122/smart-cursor-color/
;; Keywords: frames, faces, convenience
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
;; If installed from MELPA:
;;       (smart-cursor-color-mode 1)
;;
;; If installed manually:
;;       (add-to-list 'load-path "path-to-installed-directory")
;;       (require 'smart-cursor-color)
;;       (smart-cursor-color-mode 1)
;;
;; The cursor color follows the foreground color of the character at
;; point.  Background-only faces such as `hl-line' or `region' do not
;; hide the underlying text color, so the mode works together with
;; `hl-line-mode' and `global-hl-line-mode'.
;;
;; When Evil is active, states that define their own cursor color are
;; left alone.  States that only change the cursor shape still use the
;; smart cursor color.  See `smart-cursor-color-respect-evil-cursor'.
;;
;; Changing the cursor color is only supported on graphical frames.
;; On text terminals the mode leaves the cursor alone.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;; Change Log:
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

(defgroup smart-cursor-color nil
  "Dynamically change cursor color to match foreground at point."
  :group 'cursor
  :prefix "smart-cursor-color-")

(defcustom smart-cursor-color-ignore-modes '(org-agenda-mode)
  "List of major modes in which cursor color should not be changed."
  :type '(repeat symbol)
  :group 'smart-cursor-color)

(defcustom smart-cursor-color-respect-evil-cursor t
  "Whether to leave Evil's state cursor color alone.
When non-nil and Evil is active, do not change the cursor color if
the current Evil state specifies its own color or a function that
sets one.  States that only specify the cursor shape still use the
smart cursor color."
  :type 'boolean
  :group 'smart-cursor-color)

(defvar smart-cursor-color--saved-cursor-color nil
  "Cursor color saved when `smart-cursor-color-mode' was enabled.")

(defvar smart-cursor-color--changed nil
  "Non-nil when smart-cursor-color has changed the cursor color.")

(defvar smart-cursor-color-mode nil
  "Non-nil if `smart-cursor-color-mode' is enabled.")

(defun smart-cursor-color--valid-color (value)
  "Return VALUE if it is a usable color string, otherwise nil."
  (and (stringp value)
       (not (string= value ""))
       (not (member value '("unspecified-fg" "unspecified-bg")))
       value))

(defun smart-cursor-color--face-spec-attribute (spec attribute)
  "Return ATTRIBUTE from face SPEC, or nil.
ATTRIBUTE is either `:foreground' or `:background'.  SPEC can be a
face name, a list of face names, a face attribute plist, or a
dotted (foreground-color . COLOR) / (background-color . COLOR)
cons."
  (let ((dotted (if (eq attribute :foreground)
                    'foreground-color
                  'background-color)))
    (cond
     ((null spec) nil)
     ((symbolp spec)
      (when (facep spec)
        (smart-cursor-color--valid-color
         (if (eq attribute :foreground)
             (face-foreground spec nil t)
           (face-background spec nil t)))))
     ((not (consp spec)) nil)
     ((keywordp (car spec))
      (smart-cursor-color--valid-color (plist-get spec attribute)))
     ((eq (car spec) dotted)
      (let ((value (cdr spec)))
        (cond
         ((stringp value)
          (smart-cursor-color--valid-color value))
         ((and (consp value) (stringp (car value)))
          (smart-cursor-color--valid-color (car value)))
         (t nil))))
     ((memq (car spec) '(foreground-color background-color)) nil)
     ((or (null (cdr spec)) (consp (cdr spec)))
      (let ((result nil))
        (dolist (entry spec)
          (unless result
            (setq result
                  (smart-cursor-color--face-spec-attribute entry attribute))))
        result))
     (t nil))))

(defun smart-cursor-color--face-foreground (face)
  "Return the foreground color of FACE, or nil if it is unspecified."
  (smart-cursor-color--face-spec-attribute face :foreground))

(defun smart-cursor-color--face-background (face)
  "Return the background color of FACE, or nil if it is unspecified."
  (smart-cursor-color--face-spec-attribute face :background))

(defun smart-cursor-color--background-color ()
  "Return the background color of the selected frame."
  (or (smart-cursor-color--face-background 'default)
      (smart-cursor-color--valid-color
       (frame-parameter nil 'background-color))))

(defun smart-cursor-color--face-spec-foreground (spec)
  "Return the foreground color specified by face SPEC, or nil."
  (smart-cursor-color--face-spec-attribute spec :foreground))

(defun smart-cursor-color--face-spec-background (spec)
  "Return the background color specified by face SPEC, or nil."
  (smart-cursor-color--face-spec-attribute spec :background))

(defun smart-cursor-color--color-equal-p (a b)
  "Return non-nil if colors A and B are equal."
  (when (and (stringp a) (stringp b))
    (or (equal a b)
        (and (display-graphic-p)
             (let ((a-values (color-values a))
                   (b-values (color-values b)))
               (and a-values b-values (equal a-values b-values)))))))

(defun smart-cursor-color--overlay-priority (overlay)
  "Return the numeric priority of OVERLAY."
  (let ((priority (overlay-get overlay 'priority)))
    (if (numberp priority) priority 0)))

(defun smart-cursor-color--overlay-faces-at-point ()
  "Return faces from overlays at point, highest priority first."
  (let ((overlays (sort (overlays-at (point))
                        (lambda (a b)
                          (> (smart-cursor-color--overlay-priority a)
                             (smart-cursor-color--overlay-priority b)))))
        (faces '()))
    (dolist (overlay overlays)
      (let ((face (overlay-get overlay 'face)))
        (when face
          (setq faces (append faces (list face))))))
    faces))

(defun smart-cursor-color--foreground-at-point ()
  "Return the foreground color of the character at point.
Faces from overlays and text properties are considered in display
order.  Faces that do not specify a foreground color, such as a
background-only `hl-line' face, are skipped.  If the resulting
color is indistinguishable from the background, fall back to the
default foreground color."
  (let ((sources '()))
    (let ((read-face (get-char-property (point) 'read-face-name)))
      (when read-face
        (setq sources (append sources (list read-face)))))
    (setq sources (append sources
                          (smart-cursor-color--overlay-faces-at-point)))
    (when (bound-and-true-p font-lock-mode)
      (let ((font-lock-face (get-char-property (point) 'font-lock-face)))
        (when font-lock-face
          (setq sources (append sources (list font-lock-face))))))
    (let ((face (get-text-property (point) 'face)))
      (when face
        (setq sources (append sources (list face)))))
    (let ((foreground nil)
          (background nil))
      (dolist (spec sources)
        (unless foreground
          (setq foreground
                (smart-cursor-color--face-spec-foreground spec)))
        (unless background
          (setq background
                (smart-cursor-color--face-spec-background spec))))
      (let ((effective-background
             (or background
                 (smart-cursor-color--background-color))))
        (when (and foreground effective-background
                   (smart-cursor-color--color-equal-p foreground
                                                      effective-background))
          (setq foreground nil))
        (or foreground
            (smart-cursor-color--face-foreground 'default))))))

(defun smart-cursor-color--cursor-spec-has-color-p (spec)
  "Return non-nil if Evil cursor SPEC sets a color.
Functions are treated as color setters because they may call
`set-cursor-color'."
  (cond
   ((stringp spec) t)
   ((functionp spec) t)
   ((consp spec)
    (or (smart-cursor-color--cursor-spec-has-color-p (car spec))
        (smart-cursor-color--cursor-spec-has-color-p (cdr spec))))
   (t nil)))

(defun smart-cursor-color--evil-manages-cursor-p ()
  "Return non-nil if Evil should control the cursor color."
  (and smart-cursor-color-respect-evil-cursor
       (bound-and-true-p evil-local-mode)
       (bound-and-true-p evil-state)
       (fboundp 'evil-state-property)
       (smart-cursor-color--cursor-spec-has-color-p
        (evil-state-property evil-state :cursor t))))

(defun smart-cursor-color--update ()
  "Update the cursor color to match the foreground at point."
  (with-demoted-errors "smart-cursor-color: %S"
    (when (and smart-cursor-color-mode
               (display-graphic-p)
               (not (memq major-mode smart-cursor-color-ignore-modes))
               (not (smart-cursor-color--evil-manages-cursor-p)))
      (let ((color (smart-cursor-color--foreground-at-point)))
        (when color
          (let ((current (frame-parameter nil 'cursor-color)))
            (unless (equal color current)
              (setq smart-cursor-color--changed t)
              (set-cursor-color color))))))))

(defun smart-cursor-color--restore-cursor-color ()
  "Restore the cursor color saved when the mode was enabled."
  (when smart-cursor-color--changed
    (let ((saved smart-cursor-color--saved-cursor-color)
          (current (frame-parameter nil 'cursor-color)))
      (cond
       ((and (stringp saved) (not (equal saved current)))
        (set-cursor-color saved))
       ((and (null saved) current)
        (set-frame-parameter nil 'cursor-color nil)))))
  (setq smart-cursor-color--changed nil
        smart-cursor-color--saved-cursor-color nil))

(defun smart-cursor-color--on-window-selection-change (_frame)
  "Update cursor color after the selected window changes."
  (smart-cursor-color--update))

(defun smart-cursor-color--install-hooks ()
  "Install hooks used by `smart-cursor-color-mode'."
  (add-hook 'post-command-hook #'smart-cursor-color--update)
  (when (boundp 'window-selection-change-functions)
    (add-hook 'window-selection-change-functions
              #'smart-cursor-color--on-window-selection-change)))

(defun smart-cursor-color--remove-hooks ()
  "Remove hooks used by `smart-cursor-color-mode'."
  (remove-hook 'post-command-hook #'smart-cursor-color--update)
  (when (boundp 'window-selection-change-functions)
    (remove-hook 'window-selection-change-functions
                 #'smart-cursor-color--on-window-selection-change)))

;;;###autoload
(define-minor-mode smart-cursor-color-mode
  "Dynamically change cursor color to match the foreground at point.
This is a global minor mode.  It has no visible effect on text
terminals, where Emacs cannot set the cursor color."
  :lighter " scc"
  :global t
  :group 'smart-cursor-color
  (if smart-cursor-color-mode
      (progn
        (setq smart-cursor-color--saved-cursor-color
              (frame-parameter nil 'cursor-color))
        (setq smart-cursor-color--changed nil)
        (smart-cursor-color--install-hooks)
        (smart-cursor-color--update))
    (smart-cursor-color--remove-hooks)
    (smart-cursor-color--restore-cursor-color)))

(provide 'smart-cursor-color)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; smart-cursor-color.el ends here