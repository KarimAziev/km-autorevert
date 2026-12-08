;;; km-autorevert.el --- Automatically revert buffers when switching windows -*- lexical-binding: t; -*-

;; Copyright (C) 2025 Karim Aziiev <karim.aziiev@gmail.com>

;; Author: Karim Aziiev <karim.aziiev@gmail.com>
;; URL: https://github.com/KarimAziev/km-autorevert
;; Version: 0.1.0
;; Keywords: files
;; Package-Requires: ((emacs "27.1"))
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is NOT part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Automatically revert buffers when switching windows or buffers.

;;; Code:

(require 'autorevert)
(require 'cl-lib)

(defcustom km-autorevert-switch-buffer-hook '(km-autorevert--revert-buffer)
  "Hook run in buffers displayed on a frame whose window buffers changed.
Each displayed buffer is checked once, including those in unselected windows.
Also run in the current buffer when an Emacs server client selects it."
  :type 'hook
  :group 'auto-revert)

(defcustom km-autorevert-switch-window-hook '(km-autorevert--revert-buffer)
  "Hook run in the selected buffer after switching windows within a frame."
  :type 'hook
  :group 'auto-revert)

(defcustom km-autorevert-switch-frame-hook '(km-autorevert--revert-buffers)
  "Hook triggered when switching frames to auto-revert buffers.

A hook that runs functions when switching frames to automatically
revert buffers.  This hook is triggered when a frame gains focus,
allowing for automatic buffer updates.

Functions added to this hook should handle buffer reversion tasks
to ensure that the content displayed is up-to-date."
  :type 'hook
  :group 'auto-revert)

(defcustom km-autorevert--switch-frame-hook-debounce-delay 2.0
  "The delay for which `km-autorevert-switch-frame-hook' won't trigger again.

This exists to prevent switch-frame hooks getting triggered too aggressively."
  :group 'auto-revert
  :type 'float)

(defcustom km-autorevert-buffers-selection 'km-autorevert-get-visible-buffers
  "Function determining which buffers to auto-revert, defaulting to visible ones.

Determines which buffers should be considered for auto-reversion.

The value can be a function that returns a list of buffers to be
auto-reverted.  The default function is `km-autorevert-get-visible-buffers',
which selects buffers currently visible in windows.

Alternatively, it can be set to `buffer-list' to consider all buffers,
or a custom function that returns a list of live buffers.  The custom function
should be defined to take no arguments and return a list of buffers.

Note that additional checks will be run also by
`km-autorevert-buffer-predicate'."
  :group 'auto-revert
  :type
  '(radio
    (function-item km-autorevert-get-visible-buffers)
    (function-item buffer-list)
    (function
     :tag "Custom function"
     :doc
     "This function will be called without arguments and should return list of live buffers")))

(defcustom km-autorevert-buffer-predicate 'km-autorevert-should-revert-p
  "Predicate function determining if the current buffer should be auto-reverted.

The function is called without arguments and should return non-nil if the
current buffer should be reverted."
  :group 'auto-revert
  :type
  '(radio
    (function-item km-autorevert-should-revert-p)
    (function
     :tag "Custom predicate"
     :doc
     "The function is called without arguments.")))


(defun km-autorevert-should-revert-p ()
  "Return non-nil if the current file buffer is eligible for auto-reversion.
Skip buffers managed by local Auto Revert modes, active minibuffer sessions,
unreadable files, and remote files unless `auto-revert-remote-files' is non-nil.
Emacs checks for unsaved edits and file changes before actually reverting."
  (and
   buffer-file-name
   (not (bound-and-true-p auto-revert-mode))
   (not (bound-and-true-p auto-revert-tail-mode))
   (not (active-minibuffer-window))
   (or auto-revert-remote-files
       (not (file-remote-p buffer-file-name)))
   (file-readable-p buffer-file-name)))

(defvar km-autorevert-mode)

(defvar km-autorevert--last-focus-state nil
  "Alist of frames and their most recently observed focus states.")

(defun km-autorevert--revert-buffer ()
  "Revert the current buffer if `km-autorevert-buffer-predicate' permits it."
  (when (and km-autorevert-mode
             (funcall km-autorevert-buffer-predicate))
    (let ((auto-revert-mode t))
      (auto-revert-handler))))

(defun km-autorevert--revert-buffers ()
  "Check buffers returned by `km-autorevert-buffers-selection'.
Apply `km-autorevert-buffer-predicate' in each live buffer."
  (when (and km-autorevert-mode
             (not (bound-and-true-p global-auto-revert-mode))
             (not (active-minibuffer-window)))
    (dolist (buf (funcall km-autorevert-buffers-selection))
      (when (buffer-live-p buf)
        (with-current-buffer buf
          (km-autorevert--revert-buffer))))))

(defun km-autorevert-get-visible-buffers (&optional buffer-list all-frames)
  "Return visible buffers, optionally filtering by BUFFER-LIST and ALL-FRAMES.

When BUFFER-LIST is non-nil, return only visible buffers belonging to that list.
The result contains each buffer once and excludes minibuffer windows.

Optional argument ALL-FRAMES, if non-nil, includes buffers from all visible
frames."
  (let ((buffers
         (delete-dups
          (cl-loop for frame in (if all-frames (visible-frame-list)
                                  (list (selected-frame)))
                   if (window-list frame 'no-minibuffer)
                   nconc (mapcar #'window-buffer it)))))
    (if buffer-list
        (cl-loop for buf in buffers
                 when (memq buf buffer-list)
                 collect buf)
      buffers)))

(defun km-autorevert--run-switch-buffer-hooks (&optional frame)
  "Run `km-autorevert-switch-buffer-hook' for displayed buffers on FRAME.
When FRAME is nil, run the hook in the current buffer for `server-switch-hook'."
  (when km-autorevert-mode
    (let ((gc-cons-threshold most-positive-fixnum))
      (if frame
          (let (seen)
            (dolist (window (window-list frame 'no-minibuffer))
              (let ((buffer (window-buffer window)))
                (unless (memq buffer seen)
                  (push buffer seen)
                  (with-selected-window window
                    (run-hooks 'km-autorevert-switch-buffer-hook))))))
        (run-hooks 'km-autorevert-switch-buffer-hook)))))

(defun km-autorevert--run-switch-window-hooks (frame)
  "Run `km-autorevert-switch-window-hook' after selecting a window on FRAME.
Skip frame switches and transitions involving the minibuffer."
  (when (and km-autorevert-mode
             (eq (old-selected-frame) frame))
    (with-selected-window (frame-selected-window frame)
      (let ((previous (old-selected-window)))
        ;; The window selected at the last redisplay may have been deleted.
        (unless (or (minibufferp)
                    (and (window-live-p previous)
                         (window-minibuffer-p previous)))
          (let ((gc-cons-threshold most-positive-fixnum))
            (run-hooks 'km-autorevert-switch-window-hook)))))))

(defun km-autorevert--run-switch-frame-hooks (_windows)
  "Run focus hooks for eligible frames before redisplaying WINDOWS.
Remove this one-shot callback before running user hooks."
  (remove-hook 'pre-redisplay-functions
               #'km-autorevert--run-switch-frame-hooks)
  (when km-autorevert-mode
    (let ((gc-cons-threshold most-positive-fixnum))
      (dolist (fr (visible-frame-list))
        (let ((state (frame-focus-state fr)))
          (when (and state (not (eq state 'unknown)))
            (let ((last-update (frame-parameter fr 'km-autorevert--last-focus)))
              (when (or (null last-update)
                        (> (float-time (time-subtract (current-time) last-update))
                           km-autorevert--switch-frame-hook-debounce-delay))
                (with-selected-frame fr
                  (unwind-protect
                      (let ((inhibit-redisplay t))
                        (run-hooks 'km-autorevert-switch-frame-hook))
                    (set-frame-parameter fr 'km-autorevert--last-focus
                                         (current-time))))))))))))

(defun km-autorevert--schedule-frame-check ()
  "Schedule focus hooks for the next redisplay when frame focus changes."
  (when km-autorevert-mode
    (let ((state (mapcar (lambda (frame)
                          (cons frame (frame-focus-state frame)))
                        (frame-list))))
      (unless (equal km-autorevert--last-focus-state state)
        (setq km-autorevert--last-focus-state state)
        (add-hook 'pre-redisplay-functions
                  #'km-autorevert--run-switch-frame-hooks)))))

;;;###autoload
(define-minor-mode km-autorevert-mode
  "Automatically revert buffers when switching windows or buffers.

Enable automatic buffer reversion when certain events occur, such as switching
windows or buffers, and after saving files.

This mode ensures that buffers in visible windows are up-to-date by running
specified hooks when these events happen."
  :group 'files
  :global t
  (remove-function after-focus-change-function
                   #'km-autorevert--schedule-frame-check)
  (remove-hook 'pre-redisplay-functions
               #'km-autorevert--run-switch-frame-hooks)
  (remove-hook 'window-selection-change-functions
               #'km-autorevert--run-switch-window-hooks)
  (remove-hook 'window-buffer-change-functions
               #'km-autorevert--run-switch-buffer-hooks)
  (remove-hook 'server-switch-hook
               #'km-autorevert--run-switch-buffer-hooks)
  (remove-hook 'after-save-hook
               #'km-autorevert--revert-buffers)
  (setq km-autorevert--last-focus-state nil)
  (dolist (frame (frame-list))
    (set-frame-parameter frame 'km-autorevert--last-focus nil))
  (when km-autorevert-mode
    (add-function :after after-focus-change-function
                  #'km-autorevert--schedule-frame-check)
    (add-hook 'window-selection-change-functions
              #'km-autorevert--run-switch-window-hooks)
    (add-hook 'window-buffer-change-functions
              #'km-autorevert--run-switch-buffer-hooks)
    (add-hook 'server-switch-hook #'km-autorevert--run-switch-buffer-hooks)
    (add-hook 'after-save-hook #'km-autorevert--revert-buffers)))

(provide 'km-autorevert)
;;; km-autorevert.el ends here
