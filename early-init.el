;;; early-init.el --- GC suppression, native-comp, frame defaults -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Macro utilities for startup optimization (`with-gc-suppressed', `with-init-timing'),
;; native compilation settings, and early frame configuration.

;;; Code:

(defvar bootstrap--gc-idle-timer nil
  "Debounced idle timer for running deferred garbage collection.")

(defun bootstrap-schedule-idle-gc (&optional delay)
  "Schedule garbage collection to run DELAY seconds after Emacs becomes idle."
  (unless noninteractive
    (when (timerp bootstrap--gc-idle-timer)
      (cancel-timer bootstrap--gc-idle-timer))
    (setq bootstrap--gc-idle-timer
          (run-with-idle-timer (or delay 16) nil
                               (lambda ()
                                 (setq bootstrap--gc-idle-timer nil)
                                 (garbage-collect))))))

(defmacro with-gc-suppressed (&rest body)
  "Execute BODY with garbage collection temporarily suppressed.
Defers cleanup to an idle timer after execution completes."
  `(let ((gc-cons-threshold 8000000000000000)
         (file-name-handler-alist nil)
         (gc-cons-percentage 1.0))
     (prog1
	 (progn ,@body)
       (bootstrap-schedule-idle-gc 8))))

(defvar bootstrap--init-timing-enabled (member "--with-init-timing" command-line-args)
  "Non-nil when `--with-init-timing' was passed on the command line.")

(defvar bootstrap--init-timing-events nil
  "Init phase timings collected before `logx' is available.")

(defun bootstrap-flush-init-timing ()
  "Emit recorded `bootstrap--init-timing-events' to `logx' and clear them."
  (when-let* ((events (nreverse bootstrap--init-timing-events)))
    (setq bootstrap--init-timing-events nil)
    (when (fboundp 'logx-set-category-level)
      (logx-set-category-level 'init 'debug)
      (seq-do (pcase-lambda (`(,phase ,msg ,dur))
                (logx-debug :cat 'init :msg msg :phase phase :duration_s dur))
              events))))

(defmacro with-init-timing (phase msg &rest body)
  "Measure init PHASE MSG when `--with-init-timing' is enabled."
  (declare (indent 2) (debug t))
  (let ((start (make-symbol "start")))
    `(if bootstrap--init-timing-enabled
         (let ((,start (current-time)))
           (prog1 (progn ,@body)
             (push (list ,phase ,msg (float-time (time-since ,start)))
                   bootstrap--init-timing-events)))
       ,@body)))

(setq user-emacs-directory (expand-file-name user-emacs-directory))

(setq server-use-tcp t)
;; (setq server-host "127.0.0.1")
;; (setq server-port 2286)

(setq package-quickstart t)
(setq package-enable-at-startup nil)
(setq use-package-expand-minimally t)
(setq load-prefer-newer t)
(setq gc-cons-threshold (* 128 1024 1024))
(setq gc-cons-percentage 0.2)
(setq read-process-output-max 1048576) ;; 1MB

(setq confirm-kill-processes nil)
(setq confirm-nonexistent-file-or-buffer nil)
(setq select-enable-clipboard nil)

(setq find-file-visit-truename t)
(setq shell-command-dont-erase-buffer 'end-last-out)
(setq ns-function-modifier 'hyper) ;; darwin
(setq ns-command-modifier 'meta) ;; darwin
(setq ns-option-modifier 'super) ;; darwin

(setq default-frame-alist
      '((tool-bar-lines . 0)
        (menu-bar-lines . 0)
        (vertical-scroll-bars . nil)
        (alpha . 95)
        (font . "Source Code Pro-13")))

(when (string-match "NATIVE_COMP" system-configuration-features)
  (setcar native-comp-eln-load-path (expand-file-name "~/.cache/emacs/eln/"))
  (setq native-comp-async-report-warnings-errors nil)
  (setq native-comp-jit-compilation nil)
  (setq native-compile-prune-cache t))

(add-hook 'after-init-hook #'bootstrap-flush-init-timing)

(provide 'early-init)
;;; early-init.el ends here
