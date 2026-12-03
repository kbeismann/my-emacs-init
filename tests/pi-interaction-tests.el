;;; pi-interaction-tests.el --- Pi snippet interaction tests -*- lexical-binding: t; coding: utf-8 -*-

;;; Commentary:

;; Load the primary init file and lisp/appearance.el before running these tests
;; so the scratch files use the same Markdown hooks as interactive editing.

;;; Code:

(require 'ert)
(require 'visual-fill-column)

(ert-deftest my/pi-interaction-layout-is-display-only ()
  (let ((directory (make-temp-file "pi-user-edit-" t))
        (original-width (default-value 'visual-fill-column-width))
        (original-centering (default-value 'visual-fill-column-center-text))
        (original-fullscreen (frame-parameter nil 'fullscreen))
        (text (concat (make-string 400 ?x) "\n")))
    (unwind-protect
        (progn
          (dolist (relative-path
                   '("draft.md" "snippet.md" "notes.md" "other/snippet.md"))
            (let ((file-path (expand-file-name relative-path directory))
                  (pi-snippet (equal relative-path "snippet.md")))
              (make-directory (file-name-directory file-path) t)
              (with-temp-file file-path
                (insert text))
              (with-current-buffer (find-file-noselect file-path)
                (unwind-protect
                    (progn
                      (should (eq (not (null visual-line-mode)) pi-snippet))
                      (should-not visual-fill-column-mode)
                      (should (equal (buffer-string) text))
                      (should-not (buffer-modified-p))
                      (should mode-line-format)
                      (should
                       (eq
                        (eq
                         (key-binding (kbd "C-c ;")) #'my/pi-insert-comment)
                        pi-snippet))
                      (when pi-snippet
                        (should-not
                         (local-variable-p 'visual-fill-column-center-text))
                        (should-not
                         (local-variable-p 'visual-fill-column-width))
                        (should-not truncate-lines)
                        (should word-wrap)))
                  (kill-buffer (current-buffer))))))
          (should
           (equal (default-value 'visual-fill-column-width) original-width))
          (should
           (eq
            (default-value 'visual-fill-column-center-text) original-centering))
          (should
           (equal (frame-parameter nil 'fullscreen) original-fullscreen)))
      (delete-directory directory t))))

(ert-deftest my/pi-insert-comment-preserves-surrounding-text ()
  (with-temp-buffer
    (insert "Before After")
    (goto-char 8)
    (call-interactively #'my/pi-insert-comment)
    (should (equal (buffer-string) "Before [[Comment: ]]After"))
    (should
     (equal
      (buffer-substring-no-properties (point-min) (point))
      "Before [[Comment: "))
    (insert "make this less formal")
    (should
     (equal (buffer-string) "Before [[Comment: make this less formal]]After"))))

(ert-deftest my/pi-insert-comment-respects-read-only-buffers ()
  (with-temp-buffer
    (insert "Untouched")
    (setq buffer-read-only t)
    (should-error
     (call-interactively #'my/pi-insert-comment)
     :type 'buffer-read-only)
    (should (equal (buffer-string) "Untouched"))))

(ert-deftest my/pi-interaction-aligns-and-saves-markdown-tables ()
  (let* ((directory (make-temp-file "pi-user-edit-" t))
         (table "| Name |Value|\n|:---|---:|\n|longer|3|\n")
         (aligned-table
          "| Name   | Value |\n|:-------|------:|\n| longer |     3 |\n")
         (escaped-table "| Item | Note |\n|---|---|\n|a\\|b|`x|y`|\n")
         (aligned-escaped-table
          "| Item | Note  |\n|------|-------|\n| a\\|b | `x|y` |\n")
         (prefix
          (concat
           "# Review\n\n--- Your text below ---\n\n"
           "<PRE class=\"example\"><code>\n"
           table
           "</code></PRE>\n\n"
           "<!--\n"
           table
           "-->\n\n"
           "```html\n<pre>\n```\n\n"))
         (suffix
          (concat
           "\n```text\n"
           table
           "```\n\n"
           "    | code | unchanged |\n    |---|---|\n"
           "    |longer|3|\n\n| Not a table\n\nEnd.\n"))
         (text (concat prefix table "\n" escaped-table suffix))
         (aligned
          (concat prefix aligned-table "\n" aligned-escaped-table suffix)))
    (unwind-protect
        (dolist (relative-path '("snippet.md" "notes.md" "other/snippet.md"))
          (let* ((file-path (expand-file-name relative-path directory))
                 (pi-snippet (equal relative-path "snippet.md"))
                 (expected
                  (if pi-snippet
                      aligned
                    text)))
            (make-directory (file-name-directory file-path) t)
            (with-temp-file file-path
              (insert text))
            (with-current-buffer (find-file-noselect file-path)
              (unwind-protect
                  (progn
                    (should (equal (buffer-string) expected))
                    (when pi-snippet
                      (should (buffer-modified-p))
                      (my/pi-interaction-layout)
                      (should (equal (buffer-string) expected))
                      (save-buffer)
                      (with-temp-buffer
                        (insert-file-contents file-path)
                        (should (equal (buffer-string) expected)))))
                (set-buffer-modified-p nil)
                (kill-buffer (current-buffer))))))
      (delete-directory directory t))))

(ert-deftest my/pi-interaction-leaves-unsafe-tables-unchanged ()
  (let* ((directory (make-temp-file "pi-user-edit-" t))
         (file-path (expand-file-name "snippet.md" directory)))
    (unwind-protect
        (dolist (text
                 '("| A | B |\n|---|---|\n| - | - |\n"
                   "| A | B |\n|---|---|\n| : | : |\n"
                   "| - | - |\n|---|---|\n"
                   "| : | : |\n|---|---|\n"))
          (with-temp-file file-path
            (insert text))
          (with-current-buffer (find-file-noselect file-path)
            (unwind-protect
                (progn
                  (should (equal (buffer-string) text))
                  (should-not (buffer-modified-p)))
              (set-buffer-modified-p nil)
              (kill-buffer (current-buffer)))))
      (delete-directory directory t))))

(provide 'pi-interaction-tests)
;;; pi-interaction-tests.el ends here
