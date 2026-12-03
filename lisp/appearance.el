;;; appearance.el --- Appearance configuration -*- lexical-binding: t; coding: utf-8 -*-

;;; Commentary:

;; Configuration settings for Emacs's visual appearance, fonts, and display
;; enhancements, with the built-in Modus Vivendi Tinted color palette.

;;; Code:

(load-theme 'modus-vivendi-tinted t)

(setq line-spacing nil)
(setq truncate-lines t)
(setq font-lock-maximum-decoration t)
(setq diff-font-lock-syntax t)
(setq fringe-mode 1)

(setq display-line-numbers nil)
(setq display-line-numbers-width 4)
(setq display-line-numbers-widen t)

(add-hook 'prog-mode-hook #'display-line-numbers-mode)
(add-hook 'conf-mode-hook #'display-line-numbers-mode)
(add-hook 'yaml-mode-hook #'display-line-numbers-mode)

(column-number-mode 1)
(line-number-mode 1)

(setq blink-cursor-mode t)
(setq-default cursor-type 'hollow)

;; Simplify the cursor position: No proportional position (percentage) nor texts
;; like "Bot", "Top" or "All". Source:
;; http://www.holgerschurig.de/en/emacs-tayloring-the-built-in-mode-line/
(setq mode-line-position
      '((line-number-mode ("%l" (column-number-mode ":%c")))))

(use-package hl-line :init (global-hl-line-mode 1))

;; Font settings
(defvar my-font "Hack-18"
  "My default font.")

(set-face-attribute 'default nil :font my-font)
(add-to-list 'default-frame-alist `(font . ,my-font))

(custom-set-faces
 '(font-lock-keyword-face ((t (:weight bold))))
 '(font-lock-builtin-face ((t (:weight bold)))))

(defun my/pi-insert-comment ()
  "Insert a Pi feedback template and leave point inside its brackets."
  (interactive)
  (insert "[[Comment: ]]")
  (backward-char 2))

(defun my/pi-interaction-layout ()
  "Set up soft wrapping and the comment shortcut in Pi scratch files.
Leave the buffer text unchanged instead of inserting line breaks."
  (when (and buffer-file-name
             (not (file-remote-p buffer-file-name))
             (string-match-p
              "/pi-user-edit-[^/]+/snippet\\.md\\'" buffer-file-name))
    (use-local-map (copy-keymap (current-local-map)))
    (local-set-key (kbd "C-c ;") #'my/pi-insert-comment)
    (visual-line-mode 1)))

(add-hook 'find-file-hook #'my/pi-interaction-layout)

(provide 'appearance)
;;; appearance.el ends here
