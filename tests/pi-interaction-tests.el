;;; pi-interaction-tests.el --- Pi snippet layout tests -*- lexical-binding: t; coding: utf-8 -*-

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

(provide 'pi-interaction-tests)
;;; pi-interaction-tests.el ends here
