;;; smart-cursor-color.el --- Context-aware cursor color -*- lexical-binding: t; -*-

;; Copyright (C) 2013 7696122
;; Copyright (C) 2026 Frestein
;; SPDX-License-Identifier: GPL-3.0-or-later

;; Author: 7696122
;; Maintainer: Frestein <fresteinart@gmail.com>
;; Created: Thu Oct 31 21:33:34 2013 (+0900)
;; Version: 0.1.3
;; Package-Requires: ((emacs "27.1"))
;; Keywords: frames faces convenience
;; URL: https://github.com/7696122/smart-cursor-color

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or any
;; later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Change cursor color dynamically to match the foreground at point.
;; The mode works with `hl-line' and Evil, and leaves the cursor alone
;; on text terminals.  See README.org for installation and
;; customization.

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

(defvar smart-cursor-color--saved-colors nil
  "Alist of frames and their cursor colors before smart changes.
Entries have the form (FRAME . COLOR), where COLOR can be nil if the
frame had no explicit cursor color.")

(defvar smart-cursor-color-mode nil
  "Non-nil if `smart-cursor-color-mode' is enabled.")

(defun smart-cursor-color--valid-color (value)
  "Return VALUE if it is a usable color string, otherwise nil."
  (and (stringp value)
       (not (string= value ""))
       (not (member value '("unspecified-fg" "unspecified-bg")))
       value))

(defun smart-cursor-color--face-spec-attribute (spec attribute
                                                &optional depth frame)
  "Return ATTRIBUTE from face SPEC, or nil.
ATTRIBUTE is either `:foreground' or `:background'.  SPEC can be a
face name, a list of face names, a face attribute plist, or a
dotted (foreground-color . COLOR) / (background-color . COLOR)
cons.  Inline face plists are followed through `:inherit'.  FRAME
defaults to the selected frame."
  (let ((depth (or depth 0))
        (dotted (if (eq attribute :foreground)
                    'foreground-color
                  'background-color)))
    (when (< depth 10)
      (cond
       ((null spec) nil)
       ((symbolp spec)
        (when (facep spec)
          (smart-cursor-color--valid-color
           (if (eq attribute :foreground)
               (face-foreground spec frame t)
             (face-background spec frame t)))))
       ((not (consp spec)) nil)
       ((keywordp (car spec))
        (or (smart-cursor-color--valid-color (plist-get spec attribute))
            (smart-cursor-color--face-spec-attribute
             (plist-get spec :inherit) attribute (1+ depth) frame)))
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
                    (smart-cursor-color--face-spec-attribute
                     entry attribute (1+ depth) frame))))
          result))
       (t nil)))))

(defun smart-cursor-color--face-foreground (face &optional frame)
  "Return the foreground color of FACE, or nil if it is unspecified.
FRAME defaults to the selected frame."
  (smart-cursor-color--face-spec-attribute face :foreground nil frame))

(defun smart-cursor-color--face-background (face &optional frame)
  "Return the background color of FACE, or nil if it is unspecified.
FRAME defaults to the selected frame."
  (smart-cursor-color--face-spec-attribute face :background nil frame))

(defun smart-cursor-color--background-color (&optional frame)
  "Return the background color of FRAME, defaulting to the selected frame."
  (or (smart-cursor-color--face-background 'default frame)
      (smart-cursor-color--valid-color
       (frame-parameter frame 'background-color))))

(defun smart-cursor-color--color-equal-p (a b &optional frame)
  "Return non-nil if colors A and B are equal.
Colors are compared by name and, on graphical frames, by RGB
value, so that \"red\" and \"#ff0000\" count as the same color.
FRAME defaults to the selected frame."
  (when (and (stringp a) (stringp b))
    (or (equal a b)
        (and (display-graphic-p frame)
             (let ((a-values (ignore-errors (color-values a)))
                   (b-values (ignore-errors (color-values b))))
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

(defun smart-cursor-color--foreground-at-point (&optional frame)
  "Return the foreground color of the character at point.
Faces from overlays and text properties are considered in display
order.  Faces that do not specify a foreground color, such as a
background-only `hl-line' face, are skipped.  If the resulting
color is indistinguishable from the background, fall back to the
default foreground color.  FRAME defaults to the selected frame."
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
                (smart-cursor-color--face-foreground spec frame)))
        (unless background
          (setq background
                (smart-cursor-color--face-background spec frame))))
      (let ((effective-background
             (or background
                 (smart-cursor-color--background-color frame))))
        (when (and foreground effective-background
                   (smart-cursor-color--color-equal-p foreground
                                                      effective-background
                                                      frame))
          (setq foreground nil))
        (or foreground
            (smart-cursor-color--face-foreground 'default frame))))))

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

(defun smart-cursor-color--remember-cursor-color (frame)
  "Remember the cursor color of FRAME before changing it.
Does nothing when FRAME has already been recorded."
  (unless (assq frame smart-cursor-color--saved-colors)
    (push (cons frame (frame-parameter frame 'cursor-color))
          smart-cursor-color--saved-colors)))

(defun smart-cursor-color--update (&optional frame)
  "Update the cursor color to match the foreground at point.
FRAME defaults to the selected frame."
  (let ((frame (or frame (selected-frame))))
    (with-demoted-errors "smart-cursor-color: %S"
      (when (and smart-cursor-color-mode
                 (frame-live-p frame)
                 (display-graphic-p frame)
                 (not (memq major-mode smart-cursor-color-ignore-modes))
                 (not (smart-cursor-color--evil-manages-cursor-p)))
        (let ((color (smart-cursor-color--foreground-at-point frame)))
          (when color
            (let ((current (frame-parameter frame 'cursor-color)))
              (unless (smart-cursor-color--color-equal-p color current frame)
                (smart-cursor-color--remember-cursor-color frame)
                (set-frame-parameter frame 'cursor-color color)))))))))

(defun smart-cursor-color--restore-cursor-colors ()
  "Restore cursor colors saved before the mode changed them."
  (dolist (entry smart-cursor-color--saved-colors)
    (let ((frame (car entry))
          (saved (cdr entry)))
      (when (frame-live-p frame)
        (let ((current (frame-parameter frame 'cursor-color)))
          (cond
           ((and (stringp saved) (not (equal saved current)))
            (set-frame-parameter frame 'cursor-color saved))
           ((and (null saved) current)
            (set-frame-parameter frame 'cursor-color nil)))))))
  (setq smart-cursor-color--saved-colors nil))

(defun smart-cursor-color--on-window-selection-change (frame)
  "Update the cursor color in FRAME after its selected window changed."
  (when (frame-live-p frame)
    (let ((window (frame-selected-window frame)))
      (when (window-live-p window)
        (with-current-buffer (window-buffer window)
          (save-excursion
            (goto-char (window-point window))
            (smart-cursor-color--update frame)))))))

(defun smart-cursor-color--install-hooks ()
  "Install hooks used by `smart-cursor-color-mode'."
  (add-hook 'post-command-hook #'smart-cursor-color--update)
  (add-hook 'window-selection-change-functions
            #'smart-cursor-color--on-window-selection-change))

(defun smart-cursor-color--remove-hooks ()
  "Remove hooks used by `smart-cursor-color-mode'."
  (remove-hook 'post-command-hook #'smart-cursor-color--update)
  (remove-hook 'window-selection-change-functions
               #'smart-cursor-color--on-window-selection-change))

;;;###autoload
(define-minor-mode smart-cursor-color-mode
  "Dynamically change cursor color to match the foreground at point.
This is a global minor mode.  It has no visible effect on text
terminals, where Emacs cannot set the cursor color."
  :lighter nil
  :global t
  :group 'smart-cursor-color
  (if smart-cursor-color-mode
      (progn
        (smart-cursor-color--install-hooks)
        (smart-cursor-color--update))
    (smart-cursor-color--remove-hooks)
    (smart-cursor-color--restore-cursor-colors)))

(provide 'smart-cursor-color)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; smart-cursor-color.el ends here