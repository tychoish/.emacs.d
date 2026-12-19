;;; early-init.el --- GC suppression, native-comp, frame defaults -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Macro utilities for startup optimization (with-gc-suppressed, with-slow-op-timer, etc.),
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

(defvar slow-op-reporting (and (member "--with-slow-op-timing" command-line-args) t)
  "When non-nil, `with-slow-op-timer' logs any operation that exceeds
`slow-op-threshold'.")

(defvar slow-op-threshold 0.001
  "Minimum duration in seconds for `with-slow-op-timer' to emit a log message.")

(defmacro with-slow-op-timer (name &rest body)
  "Report NAME when BODY exceeds `slow-op-threshold'.
When `logx-time' is bound at macro-expansion time (such as when compiling
`init.el' with `logx' loaded in `eval-when-compile'), expands via
`logx-time' with `logx-compile-time-level' set to `notice' unless
`slow-op-reporting' is non-nil, compiling out to `(progn ,@body)' with
zero runtime `logx' impact.  Without `logx-time', expands to
`(progn ,@body)' unless `slow-op-reporting' is non-nil."
  (declare (indent defun) (debug t))
  (if (fboundp 'logx-time)
      (let ((logx-compile-time-level
             (or (and (boundp 'logx-compile-time-level)
                      logx-compile-time-level)
                 (if slow-op-reporting 'debug 'notice))))
        (macroexpand
         `(logx-time (:cat 'init :level :debug :msg ,name :threshold slow-op-threshold)
            ,@body)))
    (if (not slow-op-reporting)
        `(progn ,@body)
      `(let* ((time (current-time))
              (return-value (let ((inhibit-message t)) ,@body))
              (duration (time-to-seconds (time-since time))))
         (when (> duration slow-op-threshold)
           (let ((inhibit-message t))
             (message "[op]: %s: %.3fs" ,name duration)))
         return-value))))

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

(provide 'early-init)
;;; early-init.el ends here
