;;; km-autorevert-test.el --- Tests for km-autorevert -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Run with emacs -Q --batch -L . -l test/km-autorevert-test.el
;;          -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'km-autorevert)
(require 'server)

(defmacro km-autorevert-test--with-mode (&rest body)
  "Run BODY with isolated mode hooks and restore frame bookkeeping."
  (declare (indent 0) (debug t))
  `(let ((km-autorevert-mode nil)
         (km-autorevert-mode-hook nil)
         (km-autorevert--last-focus-state nil)
         (global-auto-revert-mode nil)
         (auto-revert-remote-files nil)
         (auto-revert-verbose nil)
         (km-autorevert-buffer-predicate #'km-autorevert-should-revert-p)
         (km-autorevert-buffers-selection #'km-autorevert-get-visible-buffers)
         (km-autorevert-switch-buffer-hook '(km-autorevert--revert-buffer))
         (km-autorevert-switch-window-hook '(km-autorevert--revert-buffer))
         (km-autorevert-switch-frame-hook '(km-autorevert--revert-buffers))
         (after-focus-change-function #'ignore)
         (pre-redisplay-functions nil)
         (window-buffer-change-functions nil)
         (window-selection-change-functions nil)
         (server-switch-hook nil)
         (after-save-hook nil)
         (frame-times (mapcar (lambda (frame)
                               (cons frame (frame-parameter
                                            frame 'km-autorevert--last-focus)))
                             (frame-list))))
     (unwind-protect
         (progn (km-autorevert-mode 1) ,@body)
       (km-autorevert-mode -1)
       (dolist (entry frame-times)
         (when (frame-live-p (car entry))
           (set-frame-parameter (car entry) 'km-autorevert--last-focus
                                (cdr entry)))))))

(defmacro km-autorevert-test--with-file (&rest body)
  "Run BODY in a temporary file buffer containing the text initial."
  (declare (indent 0) (debug t))
  `(let ((file (make-temp-file "km-autorevert-test-" nil ".txt" "initial"))
         buffer)
     (unwind-protect
         (progn
           (setq buffer (find-file-noselect file))
           (with-current-buffer buffer ,@body))
       (when (buffer-live-p buffer)
         (with-current-buffer buffer (set-buffer-modified-p nil))
         (kill-buffer buffer))
       (delete-file file))))

(ert-deftest km-autorevert-test-mode-lifecycle ()
  (km-autorevert-test--with-mode
    (let ((other-focus-calls 0))
      (add-function :before after-focus-change-function
                    (lambda () (cl-incf other-focus-calls)))
      (km-autorevert-mode 1)
      (km-autorevert-mode 1)
      (dolist (entry '((window-buffer-change-functions
                       . km-autorevert--run-switch-buffer-hooks)
                      (window-selection-change-functions
                       . km-autorevert--run-switch-window-hooks)
                      (server-switch-hook . km-autorevert--run-switch-buffer-hooks)
                      (after-save-hook . km-autorevert--revert-buffers)))
        (should (= 1 (cl-count (cdr entry) (symbol-value (car entry))))))
      (funcall after-focus-change-function)
      (should (memq #'km-autorevert--run-switch-frame-hooks
                    pre-redisplay-functions))
      (km-autorevert-mode -1)
      (should-not (advice-function-member-p
                   #'km-autorevert--schedule-frame-check
                   after-focus-change-function))
      (should-not pre-redisplay-functions)
      (should-not window-buffer-change-functions)
      (should-not window-selection-change-functions)
      (should-not server-switch-hook)
      (should-not after-save-hook)
      (should-not km-autorevert--last-focus-state)
      (funcall after-focus-change-function)
      (should (= other-focus-calls 2))
      (should-not pre-redisplay-functions))))

(ert-deftest km-autorevert-test-disabled-callbacks-are-inert ()
  (km-autorevert-test--with-mode
    (km-autorevert-mode -1)
    (let* ((calls 0)
           (callback (lambda () (cl-incf calls)))
           (km-autorevert-switch-buffer-hook (list callback))
           (km-autorevert-switch-window-hook (list callback))
           (km-autorevert-switch-frame-hook (list callback))
           (km-autorevert-buffer-predicate callback)
           (km-autorevert-buffers-selection callback))
      (km-autorevert--schedule-frame-check)
      (km-autorevert--run-switch-frame-hooks nil)
      (km-autorevert--run-switch-buffer-hooks (selected-frame))
      (km-autorevert--run-switch-window-hooks (selected-frame))
      (km-autorevert--revert-buffer)
      (km-autorevert--revert-buffers)
      (should (zerop calls))
      (should-not pre-redisplay-functions))))

(ert-deftest km-autorevert-test-predicate-applies-to-focus-and-save ()
  (km-autorevert-test--with-mode
    (km-autorevert-test--with-file
      (let* ((candidate (current-buffer))
             (dead (generate-new-buffer " *km-autorevert-dead*"))
             (km-autorevert-buffers-selection (lambda () (list dead candidate)))
             (checked nil)
             (handled nil)
             (km-autorevert-buffer-predicate
              (lambda () (push (current-buffer) checked) nil)))
        (kill-buffer dead)
        (cl-letf (((symbol-function 'auto-revert-handler)
                   (lambda () (push (current-buffer) handled)))
                  ((symbol-function 'frame-focus-state) (lambda (&optional _) t)))
          (run-hooks 'after-save-hook)
          (km-autorevert--run-switch-frame-hooks nil)
          (should (equal checked (list candidate candidate)))
          (should-not handled))))))

(ert-deftest km-autorevert-test-visible-buffer-filter ()
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (let ((candidate (current-buffer)))
        (set-window-buffer (selected-window) candidate)
        (set-window-buffer (split-window-right) candidate)
        (should (equal (km-autorevert-get-visible-buffers) (list candidate)))
        (should (equal (km-autorevert-get-visible-buffers (list candidate))
                       (list candidate)))
        (should-not (km-autorevert-get-visible-buffers
                     (list (get-buffer-create " *km-autorevert-not-visible*")))))))
  (kill-buffer " *km-autorevert-not-visible*"))

(ert-deftest km-autorevert-test-unselected-window-and-duplicate-buffers ()
  (km-autorevert-test--with-mode
    (save-window-excursion
      (delete-other-windows)
      (with-temp-buffer
        (let ((first (current-buffer)))
          (set-window-buffer (selected-window) first)
          (with-temp-buffer
            (let* ((second (current-buffer))
                   (side (split-window-right))
                   (selected (selected-window))
                   (seen nil)
                   (km-autorevert-switch-buffer-hook
                    (list (lambda ()
                            (should (eq (current-buffer)
                                        (window-buffer (selected-window))))
                            (push (current-buffer) seen)))))
              (set-window-buffer side second)
              (set-window-buffer (split-window side nil 'below) second)
              (km-autorevert--run-switch-buffer-hooks (selected-frame))
              (should (eq (selected-window) selected))
              (should (= (length seen) 2))
              (should (memq first seen))
              (should (memq second seen)))))))))

(ert-deftest km-autorevert-test-server-checks-current-buffer ()
  (km-autorevert-test--with-mode
    (with-temp-buffer
      (let* ((seen nil)
             (km-autorevert-switch-buffer-hook
              (list (lambda () (setq seen (current-buffer))))))
        (run-hooks 'server-switch-hook)
        (should (eq seen (current-buffer)))))))

(ert-deftest km-autorevert-test-window-selection-checks-target-buffer ()
  (km-autorevert-test--with-mode
    (save-window-excursion
      (delete-other-windows)
      (let ((first (selected-window))
            (frame (selected-frame)))
        (with-temp-buffer
          (let* ((candidate (current-buffer))
                 (second (split-window-right))
                 (seen nil)
                 (km-autorevert-switch-window-hook
                  (list (lambda () (push (current-buffer) seen)))))
            (set-window-buffer second candidate)
            (select-window second)
            (cl-letf (((symbol-function 'old-selected-frame) (lambda () frame))
                      ((symbol-function 'old-selected-window) (lambda () first)))
              (km-autorevert--run-switch-window-hooks frame))
            (should (equal seen (list candidate)))
            (setq seen nil)
            (cl-letf (((symbol-function 'old-selected-frame) (lambda () frame))
                      ((symbol-function 'old-selected-window)
                       (lambda () (minibuffer-window frame))))
              (km-autorevert--run-switch-window-hooks frame))
            (should-not seen)
            (cl-letf (((symbol-function 'old-selected-frame) (lambda () nil)))
              (km-autorevert--run-switch-window-hooks frame))
            (should-not seen)))))))

(ert-deftest km-autorevert-test-window-selection-after-window-deletion ()
  (km-autorevert-test--with-mode
    (save-window-excursion
      (delete-other-windows)
      (let* ((frame (selected-frame))
             (previous (split-window-right))
             (seen nil)
             (km-autorevert-switch-window-hook
              (list (lambda () (push (current-buffer) seen)))))
        (select-window previous)
        (delete-window previous)
        (should-not (window-valid-p previous))
        (cl-letf (((symbol-function 'old-selected-frame) (lambda () frame))
                  ((symbol-function 'old-selected-window) (lambda () previous)))
          (km-autorevert--run-switch-window-hooks frame))
        (should (equal seen (list (window-buffer (selected-window)))))))))

(ert-deftest km-autorevert-test-window-selection-without-previous-window ()
  (km-autorevert-test--with-mode
    (let* ((frame (selected-frame))
           (seen nil)
           (km-autorevert-switch-window-hook
            (list (lambda () (push (current-buffer) seen)))))
      (cl-letf (((symbol-function 'old-selected-frame) (lambda () frame))
                ((symbol-function 'old-selected-window) (lambda () nil)))
        (km-autorevert--run-switch-window-hooks frame))
      (should (equal seen (list (window-buffer (selected-window))))))))

(ert-deftest km-autorevert-test-bulk-check-skips-global-mode-and-minibuffer ()
  (km-autorevert-test--with-mode
    (let ((km-autorevert-buffers-selection
           (lambda () (ert-fail "Buffer selection must not run"))))
      (let ((global-auto-revert-mode t))
        (run-hooks 'after-save-hook))
      (cl-letf (((symbol-function 'active-minibuffer-window)
                 (lambda () (minibuffer-window))))
        (run-hooks 'after-save-hook)))))

(ert-deftest km-autorevert-test-focus-debounce-and-reenable ()
  (km-autorevert-test--with-mode
    (let* ((calls 0)
           (km-autorevert-switch-frame-hook (list (lambda () (cl-incf calls)))))
      (cl-letf (((symbol-function 'frame-focus-state) (lambda (&optional _) t)))
        (km-autorevert--schedule-frame-check)
        (km-autorevert--run-switch-frame-hooks nil)
        (should (= calls 1))
        (should-not pre-redisplay-functions)
        (km-autorevert--schedule-frame-check)
        (should-not pre-redisplay-functions)
        (km-autorevert--run-switch-frame-hooks nil)
        (should (= calls 1))
        (km-autorevert-mode -1)
        (km-autorevert-mode 1)
        (km-autorevert--schedule-frame-check)
        (should pre-redisplay-functions)
        (km-autorevert--run-switch-frame-hooks nil)
        (should (= calls 2))))))

(ert-deftest km-autorevert-test-focus-requires-known-focused-frame ()
  (km-autorevert-test--with-mode
    (let* ((calls 0)
           (km-autorevert-switch-frame-hook (list (lambda () (cl-incf calls)))))
      (dolist (state '(nil unknown))
        (cl-letf (((symbol-function 'frame-focus-state)
                   (lambda (&optional _) state)))
          (km-autorevert--run-switch-frame-hooks nil)))
      (should (zerop calls)))))

(ert-deftest km-autorevert-test-reverts-external-change ()
  (km-autorevert-test--with-mode
    (km-autorevert-test--with-file
      (write-region "external update" nil buffer-file-name nil 'silent)
      (set-visited-file-modtime '(0 1 0 0))
      (run-hooks 'server-switch-hook)
      (should (equal (buffer-string) "external update"))
      (should-not (buffer-modified-p)))))

(ert-deftest km-autorevert-test-preserves-unsaved-edits ()
  (km-autorevert-test--with-mode
    (km-autorevert-test--with-file
      (goto-char (point-max))
      (insert " unsaved")
      (write-region "external update" nil buffer-file-name nil 'silent)
      (set-visited-file-modtime '(0 1 0 0))
      (run-hooks 'server-switch-hook)
      (should (equal (buffer-string) "initial unsaved"))
      (should (buffer-modified-p)))))

(ert-deftest km-autorevert-test-remote-files-skipped-before-io ()
  (km-autorevert-test--with-mode
    (with-temp-buffer
      (setq buffer-file-name "/ssh:example.invalid:/file")
      (cl-letf (((symbol-function 'file-readable-p)
                 (lambda (_) (ert-fail "Remote file readability was probed"))))
        (should-not (km-autorevert-should-revert-p))))))

(ert-deftest km-autorevert-test-respects-local-auto-revert-modes ()
  (km-autorevert-test--with-mode
    (km-autorevert-test--with-file
      (let ((auto-revert-mode t))
        (should-not (km-autorevert-should-revert-p)))
      (let ((auto-revert-tail-mode t))
        (should-not (km-autorevert-should-revert-p))))))

(provide 'km-autorevert-test)
;;; km-autorevert-test.el ends here
