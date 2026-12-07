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

(defconst my/pi-interaction-test-document
  (concat
   "# Review\n\nGuidance only - not part of your returned text.\n\n"
   "## Context\n\nEdit directly or add `[[Comment: Example feedback.]]`.\n\n"
   "--- Your text below ---\n"
   "Draft wording. [[Comment: Existing feedback.]]\n"
   "--- General comments below ---\n"))

(defun my/pi-interaction-test-with-document
    (document assertions &optional filename)
  "Open DOCUMENT through real scratch-file hooks and run ASSERTIONS.
Use FILENAME instead of snippet.md when testing an ordinary buffer."
  (let* ((directory (make-temp-file "pi-user-edit-" t))
         (file-path (expand-file-name (or filename "snippet.md") directory)))
    (unwind-protect
        (progn
          (with-temp-file file-path
            (insert document))
          (with-current-buffer (find-file-noselect file-path)
            (unwind-protect
                (funcall assertions)
              (set-buffer-modified-p nil)
              (kill-buffer (current-buffer)))))
      (delete-directory directory t))))

(ert-deftest my/pi-interaction-separates-editor-regions-without-changing-text ()
  (dolist (filename '("snippet.md" "notes.md"))
    (my/pi-interaction-test-with-document
     my/pi-interaction-test-document
     (lambda ()
       (font-lock-ensure)
       (should
        (equal
         (buffer-substring-no-properties (point-min) (point-max))
         my/pi-interaction-test-document))
       (should-not (buffer-modified-p))
       (if (equal filename "notes.md")
           (progn
             (should-not my/pi-interaction-overlays)
             (should-not
              (memq #'my/pi-interaction-refresh after-change-functions)))
         (goto-char (point-min))
         (search-forward "## Context")
         (should
          (eq
           (get-char-property (match-beginning 0) 'face)
           'my/pi-interaction-guidance-face))
         (search-forward "--- Your text below ---")
         (let* ((heading
                 (match-beginning 0))
                (display (get-char-property heading 'display)))
           (should (string-match-p "YOUR DRAFT.*\n\n\\'" display))
           (should-not (get-char-property heading 'after-string))
           (should
            (eq
             (get-text-property (1- (length display)) 'face display)
             'my/pi-interaction-draft-face)))
         (search-forward "Draft wording.")
         (should
          (eq
           (get-char-property (match-beginning 0) 'face)
           'my/pi-interaction-draft-face))
         (search-forward "[[Comment: Existing feedback.]]")
         (should
          (eq
           (get-char-property (match-beginning 0) 'face)
           'my/pi-interaction-comment-face))
         (search-forward "--- General comments below ---")
         (should
          (string-match-p
           "GENERAL COMMENTS" (get-char-property (match-beginning 0) 'display)))
         (should
          (equal (buffer-substring-no-properties (point) (point-max)) "\n")))
       (let ((file-path buffer-file-name))
         (save-buffer)
         (with-temp-buffer
           (insert-file-contents file-path)
           (should (equal (buffer-string) my/pi-interaction-test-document)))))
     filename)))

(ert-deftest my/pi-interaction-preserves-visual-line-navigation ()
  (dolist (draft
           (list
            "First draft line."
            (concat
             "First draft line. "
             (mapconcat #'identity (make-list 30 "More words") " "))))
    (my/pi-interaction-test-with-document
     (concat
      "# Review\n\nGuidance only - not part of your returned text.\n\n"
      "Guidance wording.\n"
      "--- Your text below ---\n"
      draft
      "\nSecond draft line.\n"
      "--- General comments below ---\n"
      "Feedback wording.\n")
     (lambda ()
       (save-window-excursion
         (switch-to-buffer (current-buffer))
         (delete-other-windows)
         (redisplay t)
         (dolist (target
                  '("Guidance wording."
                    "First draft line."
                    "Second draft line."
                    "Feedback wording."))
           (goto-char (point-min))
           (search-forward target)
           (let ((begin (line-beginning-position))
                 (end (line-end-position)))
             (dolist (offset '(0 3))
               (goto-char (+ begin offset))
               (call-interactively (key-binding (kbd "C-e")))
               (should (> (point) (+ begin offset)))
               (if (and (equal target "First draft line.")
                        (> (length draft) (window-width)))
                   (should (< (point) end))
                 (should (= (point) end)))
               (call-interactively (key-binding (kbd "C-a")))
               (should (= (point) begin)))))
         (goto-char (point-min))
         (search-forward "--- Your text below ---\n")
         (insert "Edited ")
         (redisplay t)
         (let ((begin (line-beginning-position)))
           (call-interactively (key-binding (kbd "C-e")))
           (should (> (point) begin))))))))

(ert-deftest my/pi-interaction-preserves-active-region-highlighting ()
  (my/pi-interaction-test-with-document
   (concat my/pi-interaction-test-document "General feedback.\n")
   (lambda ()
     (save-window-excursion
       (switch-to-buffer (current-buffer))
       (delete-other-windows)
       (dolist (target
                '("Edit directly"
                  "Draft wording."
                  "[[Comment: Existing feedback.]]"
                  "General feedback."))
         (goto-char (point-min))
         (search-forward target)
         (let* ((begin (match-beginning 0))
                (end (match-end 0))
                (original-face (get-char-property begin 'face)))
           (dolist (selection '(inside whole-buffer))
             (goto-char
              (if (eq selection 'inside)
                  begin
                (point-min)))
             (let ((last-command nil))
               (call-interactively (key-binding (kbd "C-SPC"))))
             (goto-char
              (if (eq selection 'inside)
                  end
                (point-max)))
             (should (use-region-p))
             (should
              (= (region-beginning)
                 (if (eq selection 'inside)
                     begin
                   (point-min))))
             (should
              (= (region-end)
                 (if (eq selection 'inside)
                     end
                   (point-max))))
             (redisplay t)
             (should (eq (get-char-property begin 'face) 'region))
             (my/pi-interaction-refresh)
             (redisplay t)
             (should (eq (get-char-property begin 'face) 'region))
             (deactivate-mark)
             (redisplay t)
             (should (eq (get-char-property begin 'face) original-face)))))
       (should-not (buffer-modified-p))
       (should
        (equal
         (buffer-substring-no-properties (point-min) (point-max))
         (concat my/pi-interaction-test-document "General feedback.\n")))))))

(ert-deftest my/pi-interaction-updates-comments-and-regions-after-edits ()
  (my/pi-interaction-test-with-document
   my/pi-interaction-test-document
   (lambda ()
     (goto-char (point-min))
     (search-forward "--- Your text below ---\n")
     (let ((comment-begin (point)))
       (call-interactively #'my/pi-insert-comment)
       (insert "New [feedback] here")
       (font-lock-ensure)
       (should
        (eq
         (get-char-property comment-begin 'face)
         'my/pi-interaction-comment-face))
       (save-restriction
         (narrow-to-region
          comment-begin
          (+ comment-begin (length "[[Comment: New [feedback] here]]")))
         (goto-char (- (point-max) 2))
         (insert "!")
         (font-lock-ensure)
         (should (buffer-narrowed-p))
         (should
          (eq
           (get-char-property comment-begin 'face)
           'my/pi-interaction-comment-face)))
       (delete-region
        comment-begin
        (+ comment-begin (length "[[Comment: New [feedback] here!]]"))))
     (should
      (equal
       (buffer-substring-no-properties (point-min) (point-max))
       my/pi-interaction-test-document))
     (should
      (= (cl-count-if
          (lambda (overlay)
            (eq (overlay-get overlay 'face) 'my/pi-interaction-comment-face))
          my/pi-interaction-overlays)
         1))
     (goto-char (point-max))
     (insert "General feedback.")
     (should
      (eq
       (get-char-property (1- (point)) 'face) 'my/pi-interaction-feedback-face))
     (should
      (equal
       (buffer-substring-no-properties (point-min) (point-max))
       (concat my/pi-interaction-test-document "General feedback."))))))

(ert-deftest my/pi-interaction-recognizes-escaped-footer-boundaries ()
  (let* ((document
          (replace-regexp-in-string "--- General comments below ---"
                                    "---- General comments below ----"
                                    my/pi-interaction-test-document
                                    t
                                    t))
         (document
          (replace-regexp-in-string
           "Draft wording\\."
           "Draft wording.\n--- General comments below ---\nMore draft."
           document
           t
           t)))
    (my/pi-interaction-test-with-document
     document
     (lambda ()
       (goto-char (point-min))
       (search-forward "--- General comments below ---")
       (should-not (get-char-property (match-beginning 0) 'display))
       (search-forward "More draft.")
       (should
        (eq
         (get-char-property (match-beginning 0) 'face)
         'my/pi-interaction-draft-face))
       (search-forward "---- General comments below ----")
       (should
        (string-match-p
         "GENERAL COMMENTS" (get-char-property (match-beginning 0) 'display)))
       (delete-region (match-beginning 0) (match-end 0))
       (should-not my/pi-interaction-overlays)
       (goto-char (point-max))
       (insert "---- General comments below ----\n")
       (should my/pi-interaction-overlays)))))

(provide 'pi-interaction-tests)
;;; pi-interaction-tests.el ends here
