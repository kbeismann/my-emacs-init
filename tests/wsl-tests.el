;;; wsl-tests.el --- Monitor font regression tests -*- lexical-binding: t; coding: utf-8 -*-

;;; Commentary:

;; Run from the repository root with:
;; emacs -Q --batch -L lisp -l tests/wsl-tests.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'wsl)

;; Exercise the callback directly so timer scheduling cannot affect the tests.
(cancel-function-timers #'my/adjust-font-size-for-monitor)

(defmacro my/with-font-monitor-test (&rest body)
  "Run BODY with simulated monitors and isolated frame font state."
  (declare (indent 0) (debug t))
  `(let* ((target-frame (selected-frame))
          (monitor-attributes '((geometry 0 0 1920 1080)))
          (original-monitor (frame-parameter target-frame 'my/font-monitor))
          (original-height (face-attribute 'default :height target-frame))
          (original-family (face-attribute 'default :family target-frame)))
     (unwind-protect
         (cl-letf (((symbol-function 'frame-monitor-attributes)
                    (lambda (&optional _frame) monitor-attributes)))
           (set-frame-parameter target-frame 'my/font-monitor nil)
           ,@body)
       (set-frame-parameter target-frame 'my/font-monitor original-monitor)
       (set-face-attribute 'default target-frame
                           :height original-height
                           :family original-family))))

(ert-deftest my/monitor-font-initial-baselines ()
  (my/with-font-monitor-test
    (my/adjust-font-size-for-monitor target-frame)
    (should (= (face-attribute 'default :height target-frame) 100))
    (setq monitor-attributes '((geometry 0 0 3840 2160)))
    (my/adjust-font-size-for-monitor target-frame)
    (should (= (face-attribute 'default :height target-frame) 150))))

(ert-deftest my/monitor-font-preserves-manual-height ()
  (my/with-font-monitor-test
    (my/adjust-font-size-for-monitor)
    (set-face-attribute 'default target-frame :height 110)
    (my/adjust-font-size-for-monitor)
    (should (= (face-attribute 'default :height target-frame) 110))))

(ert-deftest my/monitor-font-ignores-unrelated-monitor-attributes ()
  (my/with-font-monitor-test
    (my/adjust-font-size-for-monitor)
    (set-face-attribute 'default target-frame :height 110)
    (setq monitor-attributes
          '((geometry 0 0 1920 1080) (workarea 0 0 1920 1040)))
    (my/adjust-font-size-for-monitor)
    (should (= (face-attribute 'default :height target-frame) 110))))

(ert-deftest my/monitor-font-resets-on-same-size-monitor-change ()
  (my/with-font-monitor-test
    (my/adjust-font-size-for-monitor)
    (set-face-attribute 'default target-frame :height 110)
    (setq monitor-attributes '((geometry 1920 0 1920 1080)))
    (my/adjust-font-size-for-monitor)
    (should (= (face-attribute 'default :height target-frame) 100))))

(ert-deftest my/monitor-font-detects-monitor-name-changes ()
  (my/with-font-monitor-test
    (my/adjust-font-size-for-monitor)
    (set-face-attribute 'default target-frame :height 110)
    (setq monitor-attributes
          '((name . "another-monitor") (geometry 0 0 1920 1080)))
    (my/adjust-font-size-for-monitor)
    (should (= (face-attribute 'default :height target-frame) 100))))

(ert-deftest my/monitor-font-waits-for-monitor-geometry ()
  (my/with-font-monitor-test
    (setq monitor-attributes nil)
    (set-face-attribute 'default target-frame :height 110)
    (my/adjust-font-size-for-monitor)
    (should (= (face-attribute 'default :height target-frame) 110))
    (setq monitor-attributes '((geometry 0 0 1920 1080)))
    (my/adjust-font-size-for-monitor)
    (should (= (face-attribute 'default :height target-frame) 100))))

(provide 'wsl-tests)
;;; wsl-tests.el ends here
