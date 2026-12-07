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

(defface my/pi-interaction-guidance-face
  '((t (:foreground "#b8c5d6" :background "#202a39" :extend t)))
  "Face for Pi's editing instructions."
  :group 'faces)

(defface my/pi-interaction-guidance-heading-face
  '((t (:foreground "#ffffff" :background "#354a68" :weight bold :extend t)))
  "Face for the Pi instructions heading."
  :group 'faces)

(defface my/pi-interaction-draft-face
  '((t (:foreground "#f2fff8" :background "#19352b" :extend t)))
  "Face for the user's Pi draft."
  :group 'faces)

(defface my/pi-interaction-draft-heading-face
  '((t (:foreground "#ffffff" :background "#38634d" :weight bold :extend t)))
  "Face for the Pi draft heading."
  :group 'faces)

(defface my/pi-interaction-feedback-face
  '((t (:foreground "#f1ddff" :background "#352540" :extend t)))
  "Face for general feedback to Pi."
  :group 'faces)

(defface my/pi-interaction-feedback-heading-face
  '((t (:foreground "#ffffff" :background "#65467d" :weight bold :extend t)))
  "Face for the general Pi feedback heading."
  :group 'faces)

(defface my/pi-interaction-comment-face
  '((t (:foreground "#352400" :background "#ffe29a" :weight bold)))
  "Face for inline feedback inside a Pi draft."
  :group 'faces)

(defvar-local my/pi-interaction-overlays nil
  "Display-only section and comment overlays owned by the Pi scratch buffer.")

(defvar-local my/pi-interaction-comments-separator nil
  "Exact footer selected by the tool when the scratch file was opened.")

(defun my/pi-interaction-overlay (begin end face &optional label priority)
  "Style BEGIN to END with FACE, optionally displaying LABEL at PRIORITY."
  (let ((overlay (make-overlay begin end)))
    (overlay-put overlay 'face face)
    ;; Decorations must stay below native region highlighting, including when
    ;; the selection contains entire sections or inline comments.
    (overlay-put overlay 'priority (cons -1 (or priority 10)))
    (when label
      (overlay-put overlay 'display (propertize label 'face face)))
    (push overlay my/pi-interaction-overlays)
    overlay))

(defun my/pi-interaction-refresh (&rest _changes)
  "Refresh Pi section styling and inline comments without editing any text."
  (save-restriction
    ;; Editing and fontification hooks can run while only a region is accessible.
    ;; Always find the real separators before rebuilding the display overlays.
    (widen)
    (save-excursion
      (save-match-data
        (mapc #'delete-overlay my/pi-interaction-overlays)
        (setq my/pi-interaction-overlays nil)
        (goto-char (point-min))
        (when (and my/pi-interaction-comments-separator
                   (re-search-forward "^--- Your text below ---$" nil t))
          (let ((draft-heading (match-beginning 0))
                (draft-begin (line-beginning-position 2)))
            (when (re-search-forward (concat
                                      "^"
                                      (regexp-quote
                                       my/pi-interaction-comments-separator)
                                      "$")
                                     nil t)
              (let ((feedback-heading (match-beginning 0))
                    (feedback-begin (line-beginning-position 2)))
                (my/pi-interaction-overlay
                 (point-min) draft-heading 'my/pi-interaction-guidance-face)
                (my/pi-interaction-overlay
                 draft-begin feedback-heading 'my/pi-interaction-draft-face)
                (my/pi-interaction-overlay
                 feedback-begin (point-max) 'my/pi-interaction-feedback-face)
                (let ((heading-overlay
                       (my/pi-interaction-overlay
                        draft-heading
                        draft-begin
                        'my/pi-interaction-draft-heading-face
                        " YOUR DRAFT  |  Edit the wording below\n"
                        30)))
                  ;; An after-string newline traps visual-line motion at the
                  ;; draft's first character. Keep the gap inside the heading.
                  (overlay-put
                   heading-overlay 'display
                   (concat
                    (overlay-get heading-overlay 'display)
                    (propertize "\n" 'face 'my/pi-interaction-draft-face))))
                (my/pi-interaction-overlay
                 feedback-heading
                 feedback-begin
                 'my/pi-interaction-feedback-heading-face
                 " GENERAL COMMENTS  |  Feedback to Pi\n"
                 30)
                (goto-char (point-min))
                (when (re-search-forward
                       "^Guidance only - not part of your returned text\\.$"
                       draft-heading t)
                  (my/pi-interaction-overlay
                   (match-beginning 0)
                   (line-beginning-position 2)
                   'my/pi-interaction-guidance-heading-face
                   " INSTRUCTIONS  |  Not part of your draft\n"
                   30))
                (goto-char draft-begin)
                (while (re-search-forward
                        "\\[\\[Comment:\\(?:[^]]\\|][^]]\\)*\\]\\]"
                        feedback-heading t)
                  (my/pi-interaction-overlay (match-beginning 0)
                                             (match-end 0)
                                             'my/pi-interaction-comment-face
                                             nil
                                             50))))))))))

(defun my/pi-insert-comment ()
  "Insert a Pi feedback template and leave point inside its brackets."
  (interactive)
  (insert "[[Comment: ]]")
  (backward-char 2))

(defun my/pi-interaction-table-safe-p ()
  "Return non-nil when native alignment can preserve the Markdown table at point.
Leave HTML code and tables with separator-like header or body rows untouched."
  (let ((rows
         (split-string (buffer-substring-no-properties
                        (markdown-table-begin) (markdown-table-end))
                       "\n" t)))
    (and (not (nth 4 (syntax-ppss)))
         (markdown--is-delimiter-row (or (nth 1 rows) ""))
         (not (markdown--is-delimiter-row (car rows)))
         (not (cl-some #'markdown--is-delimiter-row (nthcdr 2 rows)))
         (progn
           (require 'sgml-mode)
           (not
            (save-excursion
              (with-syntax-table sgml-mode-syntax-table
                (cl-loop
                 for context = (sgml-get-context) while context thereis
                 (cl-some
                  (lambda (tag)
                    (and (member
                          (downcase (or (sgml-tag-name tag) ""))
                          '("pre" "code" "script" "style" "textarea"))
                         (not
                          (markdown-code-block-at-point-p (sgml-tag-start tag)))
                         (not
                          (markdown-inline-code-at-point-p
                           (sgml-tag-start tag)))))
                  context)))))))))

(defun my/pi-interaction-layout ()
  "Set up sections, wrapping, comments and aligned tables in Pi scratch files.
Section styling, heading spacing and comment highlighting are display-only.
Table alignment becomes part of the text saved and returned by `edit_with_user'.
Leave code blocks, prose and tables unsafe for native alignment unchanged."
  (when (and buffer-file-name
             (not (file-remote-p buffer-file-name))
             (string-match-p
              "/pi-user-edit-[^/]+/snippet\\.md\\'" buffer-file-name))
    (use-local-map (copy-keymap (current-local-map)))
    (local-set-key (kbd "C-c ;") #'my/pi-insert-comment)
    (visual-line-mode 1)
    (when (derived-mode-p 'markdown-mode)
      (font-lock-ensure)
      (save-excursion
        (goto-char (point-min))
        (while (re-search-forward markdown-table-line-regexp nil t)
          (when (markdown-table-at-point-p)
            (when (my/pi-interaction-table-safe-p)
              (markdown-table-align))
            (goto-char (markdown-table-end))))))
    ;; A draft may quote shorter footer separators. The tool appends its actual
    ;; footer last, with extra hyphens when needed to avoid those draft literals.
    (unless my/pi-interaction-comments-separator
      (setq my/pi-interaction-comments-separator
            (save-excursion
              (goto-char (point-max))
              (when (re-search-backward
                     "^\\(-\\{3,\\}\\) General comments below \\1$"
                     nil t)
                (match-string-no-properties 0)))))
    (when my/pi-interaction-comments-separator
      (add-hook 'after-change-functions #'my/pi-interaction-refresh nil t)
      (my/pi-interaction-refresh))))

(add-hook 'find-file-hook #'my/pi-interaction-layout)

(provide 'appearance)
;;; appearance.el ends here
