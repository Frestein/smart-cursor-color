;;; smart-cursor-color-test.el --- Tests for smart-cursor-color -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Frestein
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; ERT tests for smart-cursor-color.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'hl-line)
(require 'smart-cursor-color)

(defvar evil-local-mode nil)
(defvar evil-state nil)

(unless (fboundp 'evil-state-property)
  (defun evil-state-property (&rest _args)
    "Stub for Evil's state property lookup in tests."
    nil))

(defface smart-cursor-color-test-red
  '((t :foreground "#ff0000"))
  "Red test face."
  :group 'smart-cursor-color)

(defface smart-cursor-color-test-green
  '((t :foreground "#00ff00"))
  "Green test face."
  :group 'smart-cursor-color)

(defface smart-cursor-color-test-bg-only
  '((t :background "#000000"))
  "Face with a background but no foreground."
  :group 'smart-cursor-color)

(defun smart-cursor-color-test--color-values (color)
  "Return RGB values for COLOR in batch mode.
`color-values' needs a graphic frame, so tests provide their own."
  (cond
   ((and (stringp color)
         (string-match
          "\\`#\\([[:xdigit:]]\\{2\\}\\)\\([[:xdigit:]]\\{2\\}\\)\\([[:xdigit:]]\\{2\\}\\)\\'"
          color))
    (list (* 257 (string-to-number (match-string 1 color) 16))
          (* 257 (string-to-number (match-string 2 color) 16))
          (* 257 (string-to-number (match-string 3 color) 16))))
   ((equal color "red") '(65535 0 0))
   ((equal color "green") '(0 65535 0))
   (t nil)))

(defmacro smart-cursor-color-test--with-graphic-frame (&rest body)
  "Run BODY with `display-graphic-p' returning non-nil."
  (declare (indent 0))
  `(cl-letf (((symbol-function 'display-graphic-p)
              (lambda (&optional _frame) t))
             ((symbol-function 'color-values)
              #'smart-cursor-color-test--color-values))
     ,@body))

(defmacro smart-cursor-color-test--with-clean-mode (&rest body)
  "Run BODY with a clean `smart-cursor-color-mode' state."
  (declare (indent 0))
  `(progn
     (when smart-cursor-color-mode
       (smart-cursor-color-mode -1))
     (let ((saved (frame-parameter nil 'cursor-color)))
       (unwind-protect
           (progn ,@body)
         (when smart-cursor-color-mode
           (smart-cursor-color-mode -1))
         (when (stringp saved)
           (set-cursor-color saved))))))

(ert-deftest smart-cursor-color-test-valid-color ()
  (should (equal (smart-cursor-color--valid-color "#ff0000") "#ff0000"))
  (should-not (smart-cursor-color--valid-color nil))
  (should-not (smart-cursor-color--valid-color ""))
  (should-not (smart-cursor-color--valid-color "unspecified-fg"))
  (should-not (smart-cursor-color--valid-color "unspecified-bg"))
  (should-not (smart-cursor-color--valid-color 'unspecified)))

(ert-deftest smart-cursor-color-test-face-foreground ()
  (should (equal (smart-cursor-color--face-foreground
                  'smart-cursor-color-test-red)
                 "#ff0000"))
  (should (equal (smart-cursor-color--face-foreground
                  '(bold smart-cursor-color-test-green))
                 "#00ff00"))
  (should (equal (smart-cursor-color--face-foreground
                  '(:foreground "#0000ff"))
                 "#0000ff"))
  (should (equal (smart-cursor-color--face-foreground
                  '(foreground-color . "#00ff00"))
                 "#00ff00"))
  (should (equal (smart-cursor-color--face-foreground
                  '((:foreground "#abcdef") smart-cursor-color-test-red))
                 "#abcdef"))
  (should-not (smart-cursor-color--face-foreground
               '(background-color . "#00ff00")))
  (should-not (smart-cursor-color--face-foreground
               '(:background "#ff0000")))
  (should-not (smart-cursor-color--face-foreground
               '(:foreground "unspecified-fg")))
  (should-not (smart-cursor-color--face-foreground nil)))

(ert-deftest smart-cursor-color-test-face-background ()
  (should (equal (smart-cursor-color--face-background
                  '(:background "#00ff00"))
                 "#00ff00"))
  (should (equal (smart-cursor-color--face-background
                  '(background-color . "#00ff00"))
                 "#00ff00"))
  (should-not (smart-cursor-color--face-background
               '(:foreground "#ff0000")))
  (should-not (smart-cursor-color--face-background
               '(foreground-color . "#ff0000"))))

(ert-deftest smart-cursor-color-test-plist-inherit ()
  (should (equal (smart-cursor-color--face-foreground
                  '(:inherit smart-cursor-color-test-red))
                 "#ff0000"))
  (should (equal (smart-cursor-color--face-foreground
                  '(:inherit (smart-cursor-color-test-red)))
                 "#ff0000"))
  (should (equal (smart-cursor-color--face-foreground
                  '(:foreground "#0000ff"
                    :inherit smart-cursor-color-test-red))
                 "#0000ff"))
  (should-not (smart-cursor-color--face-foreground '(:inherit nil)))
  (should-not (smart-cursor-color--face-foreground
               '(:inherit smart-cursor-color-test-bg-only))))

(ert-deftest smart-cursor-color-test-color-equal-p ()
  (should (smart-cursor-color--color-equal-p "#ff0000" "#ff0000"))
  (should-not (smart-cursor-color--color-equal-p "#ff0000" "#00ff00"))
  (should-not (smart-cursor-color--color-equal-p nil "#ff0000"))
  (smart-cursor-color-test--with-graphic-frame
    (should (smart-cursor-color--color-equal-p "red" "#ff0000"))
    (should-not (smart-cursor-color--color-equal-p "nonexistent-color" "red"))))

(ert-deftest smart-cursor-color-test-equivalent-color-not-reset ()
  (smart-cursor-color-test--with-clean-mode
    (smart-cursor-color-test--with-graphic-frame
      (with-temp-buffer
        (insert "hello")
        (put-text-property 1 6 'face '(:foreground "red"))
        (goto-char 2)
        (set-frame-parameter nil 'cursor-color "#ff0000")
        (smart-cursor-color-mode 1)
        (should (equal (frame-parameter nil 'cursor-color) "#ff0000"))
        (smart-cursor-color--update)
        (should (equal (frame-parameter nil 'cursor-color) "#ff0000"))
        (smart-cursor-color-mode -1)
        (should (equal (frame-parameter nil 'cursor-color) "#ff0000"))))))

(ert-deftest smart-cursor-color-test-saved-colors-per-frame ()
  (let ((smart-cursor-color--saved-colors nil)
        (params (list (cons 'frame-a (list (cons 'cursor-color "#111111")))
                      (cons 'frame-b (list (cons 'cursor-color "#222222"))))))
    (cl-letf (((symbol-function 'frame-live-p)
               (lambda (frame) (memq frame '(frame-a frame-b))))
              ((symbol-function 'frame-parameter)
               (lambda (frame parameter)
                 (cdr (assq parameter (cdr (assq frame params))))))
              ((symbol-function 'set-frame-parameter)
               (lambda (frame parameter value)
                 (setcdr (assq parameter (cdr (assq frame params))) value))))
      (smart-cursor-color--remember-cursor-color 'frame-a)
      (smart-cursor-color--remember-cursor-color 'frame-b)
      (set-frame-parameter 'frame-a 'cursor-color "#aaaaaa")
      (set-frame-parameter 'frame-b 'cursor-color "#bbbbbb")
      (smart-cursor-color--remember-cursor-color 'frame-a)
      (should (equal smart-cursor-color--saved-colors
                     '((frame-b . "#222222") (frame-a . "#111111"))))
      (smart-cursor-color--restore-cursor-colors)
      (should (equal (frame-parameter 'frame-a 'cursor-color) "#111111"))
      (should (equal (frame-parameter 'frame-b 'cursor-color) "#222222"))
      (should-not smart-cursor-color--saved-colors))))

(ert-deftest smart-cursor-color-test-enable-twice-keeps-saved-color ()
  (smart-cursor-color-test--with-clean-mode
    (smart-cursor-color-test--with-graphic-frame
      (with-temp-buffer
        (insert "hello")
        (put-text-property 1 6 'face 'smart-cursor-color-test-red)
        (goto-char 2)
        (set-frame-parameter nil 'cursor-color "#111111")
        (smart-cursor-color-mode 1)
        (should (equal (frame-parameter nil 'cursor-color) "#ff0000"))
        (smart-cursor-color-mode 1)
        (smart-cursor-color-mode -1)
        (should (equal (frame-parameter nil 'cursor-color) "#111111"))))))

(ert-deftest smart-cursor-color-test-frame-threading ()
  (let ((frame (selected-frame))
        (seen nil))
    (cl-letf (((symbol-function 'face-foreground)
               (lambda (face frame &optional _inherit)
                 (push (list face frame) seen)
                 "#123456"))
              ((symbol-function 'face-background)
               (lambda (face frame &optional _inherit)
                 (push (list face frame) seen)
                 nil)))
      (with-temp-buffer
        (insert "hello")
        (goto-char 2)
        (should (equal (smart-cursor-color--foreground-at-point frame)
                       "#123456")))
      (should seen)
      (should (cl-every (lambda (entry) (eq (cadr entry) frame))
                        seen)))))

(ert-deftest smart-cursor-color-test-handler-ignores-dead-frame ()
  (let ((smart-cursor-color--saved-colors nil))
    (cl-letf (((symbol-function 'frame-live-p) (lambda (_frame) nil)))
      (should-not (smart-cursor-color--on-window-selection-change
                   'dead-frame)))))

(ert-deftest smart-cursor-color-test-invisible-foreground-falls-back-to-default ()
  (let ((orig-fg (face-attribute 'default :foreground))
        (orig-bg (face-attribute 'default :background)))
    (unwind-protect
        (progn
          (set-face-attribute 'default nil
                              :foreground "#d8d8d8"
                              :background "#1e1e1e")
          (with-temp-buffer
            (insert "hello")
            (put-text-property 1 6 'face '(:foreground "#1e1e1e"))
            (goto-char 2)
            (should (equal (smart-cursor-color--foreground-at-point)
                           "#d8d8d8")))
          (with-temp-buffer
            (insert "hello")
            (put-text-property 1 6 'face
                               '(:foreground "#1e1e1e" :background "#ffffff"))
            (goto-char 2)
            (should (equal (smart-cursor-color--foreground-at-point)
                           "#1e1e1e"))))
      (set-face-attribute 'default nil
                          :foreground orig-fg
                          :background orig-bg))))

(ert-deftest smart-cursor-color-test-foreground-at-point-text-properties ()
  (with-temp-buffer
    (insert "hello world")
    (put-text-property 1 6 'face 'smart-cursor-color-test-red)
    (put-text-property 7 12 'face '(:foreground "#0000ff"))
    (goto-char 2)
    (should (equal (smart-cursor-color--foreground-at-point) "#ff0000"))
    (goto-char 8)
    (should (equal (smart-cursor-color--foreground-at-point) "#0000ff"))))

(ert-deftest smart-cursor-color-test-foreground-at-point-overlays ()
  (with-temp-buffer
    (insert "hello world")
    (put-text-property 1 12 'face 'smart-cursor-color-test-red)
    (let ((bg-only (make-overlay 1 12)))
      (overlay-put bg-only 'face 'smart-cursor-color-test-bg-only)
      (goto-char 3)
      (should (equal (smart-cursor-color--foreground-at-point) "#ff0000"))
      (delete-overlay bg-only))
    (let ((fg-overlay (make-overlay 1 12)))
      (overlay-put fg-overlay 'face 'smart-cursor-color-test-green)
      (goto-char 3)
      (should (equal (smart-cursor-color--foreground-at-point) "#00ff00"))
      (delete-overlay fg-overlay))))

(ert-deftest smart-cursor-color-test-hl-line-does-not-mask-text ()
  (with-temp-buffer
    (insert "hello world")
    (put-text-property 1 12 'face 'smart-cursor-color-test-red)
    (let ((hl (make-overlay 1 12)))
      (overlay-put hl 'face 'hl-line)
      (goto-char 3)
      (should (equal (smart-cursor-color--foreground-at-point) "#ff0000"))
      (delete-overlay hl))))

(ert-deftest smart-cursor-color-test-font-lock-face ()
  (with-temp-buffer
    (insert "hello")
    (put-text-property 1 6 'font-lock-face 'smart-cursor-color-test-green)
    (goto-char 2)
    (let ((font-lock-mode t))
      (should (equal (smart-cursor-color--foreground-at-point) "#00ff00")))))

(ert-deftest smart-cursor-color-test-cursor-spec-has-color-p ()
  (should (smart-cursor-color--cursor-spec-has-color-p "#ff0000"))
  (should (smart-cursor-color--cursor-spec-has-color-p '(box "#ff0000")))
  (should (smart-cursor-color--cursor-spec-has-color-p '(box . "#ff0000")))
  (should (smart-cursor-color--cursor-spec-has-color-p '(box ignore)))
  (should-not (smart-cursor-color--cursor-spec-has-color-p 'box))
  (should-not (smart-cursor-color--cursor-spec-has-color-p '(bar . 2)))
  (should-not (smart-cursor-color--cursor-spec-has-color-p '(box . 4)))
  (should-not (smart-cursor-color--cursor-spec-has-color-p nil)))

(ert-deftest smart-cursor-color-test-evil-manages-cursor ()
  (let ((evil-local-mode t)
        (evil-state 'normal)
        (smart-cursor-color-respect-evil-cursor t))
    (cl-letf (((symbol-function 'evil-state-property)
               (lambda (state _prop &optional _value)
                 (cond
                  ((eq state 'normal) 'box)
                  ((eq state 'emacs) '(box ignore))
                  ((eq state 'insert) '(bar . 2))
                  (t nil)))))
      (should-not (smart-cursor-color--evil-manages-cursor-p))
      (setq evil-state 'emacs)
      (should (smart-cursor-color--evil-manages-cursor-p))
      (setq evil-state 'insert)
      (should-not (smart-cursor-color--evil-manages-cursor-p))
      (setq smart-cursor-color-respect-evil-cursor nil
            evil-state 'emacs)
      (should-not (smart-cursor-color--evil-manages-cursor-p)))))

(ert-deftest smart-cursor-color-test-enable-updates-and-disable-restores ()
  (smart-cursor-color-test--with-clean-mode
    (smart-cursor-color-test--with-graphic-frame
      (with-temp-buffer
        (insert "hello")
        (put-text-property 1 6 'face 'smart-cursor-color-test-red)
        (goto-char 2)
        (set-cursor-color "#111111")
        (smart-cursor-color-mode 1)
        (should (equal (frame-parameter nil 'cursor-color) "#ff0000"))
        (smart-cursor-color-mode -1)
        (should (equal (frame-parameter nil 'cursor-color) "#111111"))))))

(ert-deftest smart-cursor-color-test-update-after-face-change-at-same-point ()
  (smart-cursor-color-test--with-clean-mode
    (smart-cursor-color-test--with-graphic-frame
      (with-temp-buffer
        (insert "hello")
        (put-text-property 1 6 'face 'smart-cursor-color-test-red)
        (goto-char 2)
        (set-cursor-color "#000000")
        (smart-cursor-color-mode 1)
        (should (equal (frame-parameter nil 'cursor-color) "#ff0000"))
        (put-text-property 1 6 'face 'smart-cursor-color-test-green)
        (smart-cursor-color--update)
        (should (equal (frame-parameter nil 'cursor-color) "#00ff00"))))))

(ert-deftest smart-cursor-color-test-update-reapplies-after-external-change ()
  (smart-cursor-color-test--with-clean-mode
    (smart-cursor-color-test--with-graphic-frame
      (with-temp-buffer
        (insert "hello")
        (put-text-property 1 6 'face 'smart-cursor-color-test-red)
        (goto-char 2)
        (set-cursor-color "#000000")
        (smart-cursor-color-mode 1)
        (should (equal (frame-parameter nil 'cursor-color) "#ff0000"))
        (set-cursor-color "#123456")
        (smart-cursor-color--update)
        (should (equal (frame-parameter nil 'cursor-color) "#ff0000"))))))

(ert-deftest smart-cursor-color-test-update-follows-point-without-delay ()
  (smart-cursor-color-test--with-clean-mode
    (smart-cursor-color-test--with-graphic-frame
      (with-temp-buffer
        (insert "hello world")
        (put-text-property 1 6 'face 'smart-cursor-color-test-red)
        (put-text-property 7 12 'face 'smart-cursor-color-test-green)
        (goto-char 2)
        (set-cursor-color "#000000")
        (smart-cursor-color-mode 1)
        (should (equal (frame-parameter nil 'cursor-color) "#ff0000"))
        (goto-char 8)
        (smart-cursor-color--update)
        (should (equal (frame-parameter nil 'cursor-color) "#00ff00"))))))

(ert-deftest smart-cursor-color-test-ignore-modes ()
  (smart-cursor-color-test--with-clean-mode
    (smart-cursor-color-test--with-graphic-frame
      (with-temp-buffer
        (insert "hello")
        (put-text-property 1 6 'face 'smart-cursor-color-test-red)
        (goto-char 2)
        (setq major-mode 'org-agenda-mode)
        (set-cursor-color "#000000")
        (let ((smart-cursor-color-ignore-modes '(org-agenda-mode)))
          (smart-cursor-color-mode 1)
          (should (equal (frame-parameter nil 'cursor-color) "#000000")))))))

(ert-deftest smart-cursor-color-test-tty-does-not-change-color ()
  (smart-cursor-color-test--with-clean-mode
    (cl-letf (((symbol-function 'display-graphic-p)
               (lambda (&optional _frame) nil)))
      (with-temp-buffer
        (insert "hello")
        (put-text-property 1 6 'face 'smart-cursor-color-test-red)
        (goto-char 2)
        (set-cursor-color "#000000")
        (smart-cursor-color-mode 1)
        (should (equal (frame-parameter nil 'cursor-color) "#000000"))))))

(ert-deftest smart-cursor-color-test-evil-state-color-wins ()
  (smart-cursor-color-test--with-clean-mode
    (smart-cursor-color-test--with-graphic-frame
      (let ((evil-local-mode t)
            (evil-state 'emacs)
            (smart-cursor-color-respect-evil-cursor t))
        (cl-letf (((symbol-function 'evil-state-property)
                   (lambda (&rest _) '(box ignore))))
          (with-temp-buffer
            (insert "hello")
            (put-text-property 1 6 'face 'smart-cursor-color-test-red)
            (goto-char 2)
            (set-cursor-color "#ff00ff")
            (smart-cursor-color-mode 1)
            (should (equal (frame-parameter nil 'cursor-color) "#ff00ff"))))))))

(ert-deftest smart-cursor-color-test-evil-shape-only-state-uses-smart-color ()
  (smart-cursor-color-test--with-clean-mode
    (smart-cursor-color-test--with-graphic-frame
      (let ((evil-local-mode t)
            (evil-state 'normal)
            (smart-cursor-color-respect-evil-cursor t))
        (cl-letf (((symbol-function 'evil-state-property)
                   (lambda (&rest _) 'box)))
          (with-temp-buffer
            (insert "hello")
            (put-text-property 1 6 'face 'smart-cursor-color-test-red)
            (goto-char 2)
            (set-cursor-color "#00ff00")
            (smart-cursor-color-mode 1)
            (should (equal (frame-parameter nil 'cursor-color) "#ff0000"))))))))

(ert-deftest smart-cursor-color-test-evil-policy-can-be-disabled ()
  (smart-cursor-color-test--with-clean-mode
    (smart-cursor-color-test--with-graphic-frame
      (let ((evil-local-mode t)
            (evil-state 'emacs)
            (smart-cursor-color-respect-evil-cursor nil))
        (cl-letf (((symbol-function 'evil-state-property)
                   (lambda (&rest _) '(box ignore))))
          (with-temp-buffer
            (insert "hello")
            (put-text-property 1 6 'face 'smart-cursor-color-test-red)
            (goto-char 2)
            (set-cursor-color "#ff00ff")
            (smart-cursor-color-mode 1)
            (should (equal (frame-parameter nil 'cursor-color) "#ff0000"))))))))

(ert-deftest smart-cursor-color-test-hooks-installed-and-removed ()
  (smart-cursor-color-test--with-clean-mode
    (smart-cursor-color-test--with-graphic-frame
      (smart-cursor-color-mode 1)
      (should (memq #'smart-cursor-color--update post-command-hook))
      (should (memq #'smart-cursor-color--on-window-selection-change
                    window-selection-change-functions))
      (smart-cursor-color-mode -1)
      (should-not (memq #'smart-cursor-color--update post-command-hook))
      (should-not (memq #'smart-cursor-color--on-window-selection-change
                        window-selection-change-functions)))))

(provide 'smart-cursor-color-test)
;;; smart-cursor-color-test.el ends here