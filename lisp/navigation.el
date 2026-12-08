;;; navigation.el --- Navigation configuration -*- lexical-binding: t; coding: utf-8 -*-

;; Copyright (C) 2019 Karsten E. Beismann

;; Author: Karsten Beismann
;; Homepage: https://github.com/kbeismann/emacs-init
;; Created: Tue Sep 24 21:43:39 2019 +0200

;; This file is part of my Emacs configuration.
;;
;; My Emacs configuration is free software: you can redistribute it and/or
;; modify it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or (at your
;; option) any later version.
;;
;; This program is distributed in the hope that it will be useful, but WITHOUT
;; ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
;; FOR A PARTICULAR PURPOSE. See the GNU General Public License for more
;; details.
;;
;; You should have received a copy of the GNU General Public License along with
;; this program. If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; This file contains navigation-related configurations, including AVY for
;; efficient text navigation.

;;; Code:

;; Unset and set basic bindings.
(global-unset-key (kbd "M-o")) ; Unbind face menu.
(global-unset-key (kbd "C-x C-z")) ; Unbind suspend frame.
(global-unset-key (kbd "C-z")) ; Unbind suspend in a terminal-context.
(global-set-key (kbd "M-SPC") 'cycle-spacing) ; Richer alternative to just-one-space.
(global-set-key (kbd "<Tools>") 'just-one-space) ; Alternative for WSL. Use PowerToys to bind M-SPC to <Tools>.

;; Basic bindings for multiple-cursors.
(use-package
 multiple-cursors
 :init (setq warning-suppress-types '((files))) (setq mc/always-run-for-all t)
 :bind*
 (("C-S-c C-S-c" . mc/edit-lines)
  ("C->" . mc/mark-next-like-this)
  ("C-<" . mc/mark-previous-like-this)
  ("C-M->" . mc/mark-all-like-this)))

(use-package
 projectile
 :diminish projectile-mode
 :bind (("C-c p" . projectile-command-map))
 :init (projectile-mode t)
 :config
 (setq projectile-completion-system 'helm)
 (setq projectile-indexing-method 'alien)
 (add-to-list 'projectile-globally-ignored-files ' "*ediff-merge*"))

(use-package
 avy
 :bind*
 (("M-S-SPC" . avy-goto-char)
  ;; PowerToys maps M-S-SPC to F14; X11 and GTK use different event names.
  ("<XF86Launch5>" . avy-goto-char) ("<Launch5>" . avy-goto-char))
 :config (setq avy-background t) (setq avy-all-windows t)
 ;; NOT SURE IF THIS IS CORRECT: When non-nil highlight the first decision char
 ;; with avy-lead-face-0. Do this even when the char is terminating. Normally
 ;; avy-lead-face-0 is only used for the first non-terminating decision chars.
 (setq avy-highlight-first t)

 ;; Initialize Avy's own faces without replacing its default colors.
 (avy-setup-default))

(use-package
 which-key
 :defer nil
 :diminish which-key-mode
 :config
 (setq which-key-idle-delay 1)
 (setq which-key-idle-secondary-delay 0)
 (which-key-mode 1))

;;; Footer:
(provide 'navigation)
;;; navigation.el ends here
