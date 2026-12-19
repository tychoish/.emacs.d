;;; test-init-integration.el --- Integration tests for init.el wiring -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Run in the full-config CI daemon (`builder-emacs-conf-run-ci-tests'),
;; after init.el has loaded.  These check that the pieces init.el wires
;; together are actually present: startup operations resolve to loadable
;; modes/functions, package initialization is defined, and key settings
;; point at the right places.

;;; Code:

(require 'ert)
(require 'seq)
(require 'subr-x)

(defvar sprite-startup-operations)
(defvar package-quickstart-file)
(defvar cmdr-opt-in-specs)

(ert-deftest init-integration/bootstrap-initialize-packages-defined ()
  "init.el defines `bootstrap-initialize-packages' now that bootstrap.el is gone."
  (should (fboundp 'bootstrap-initialize-packages))
  (should-not (locate-library "bootstrap")))

(ert-deftest init-integration/package-quickstart-lives-in-state-dir ()
  "The quickstart file is under `user-emacs-directory'/state."
  (should (string-prefix-p (expand-file-name "state/" user-emacs-directory)
                           (expand-file-name package-quickstart-file))))

(ert-deftest init-integration/early-init-gc-scheduler-defined ()
  "early-init.el provides the idle GC scheduler."
  (should (fboundp 'bootstrap-schedule-idle-gc)))

(ert-deftest init-integration/startup-modes-are-loadable ()
  "Every `:mode' startup operation names a defined or autoloadable function."
  (should sprite-startup-operations)
  (seq-do (lambda (op)
            (when (eq (car-safe op) :mode)
              (should (or (fboundp (cadr op))
                          (locate-library (symbol-name (cadr op)))
                          (autoloadp (symbol-function (cadr op)))))))
          sprite-startup-operations))

(ert-deftest init-integration/startup-ops-are-callable ()
  "Every `:op' startup operation names a defined or autoloadable function."
  (seq-do (lambda (op)
            (when (eq (car-safe op) :op)
              (should (fboundp (cadr op)))))
          sprite-startup-operations))

(ert-deftest init-integration/startup-hooks-registered ()
  "Startup lifecycle hooks are owned by sprite/cmdr and registered by init.el."
  (should (memq #'sprite-startup-run emacs-startup-hook))
  (should (memq #'sprite-startup-mark-complete emacs-startup-hook))
  (should (memq #'sprite-state-set-up-custom-file after-init-hook))
  (should (memq #'cmdr-frame-apply-silent-startup after-init-hook)))

(ert-deftest init-integration/core-packages-load ()
  "Core packages the config depends on can be required from the load path."
  (seq-do (lambda (feature) (should (require feature)))
          '(sprite cmdr arch-elpa-bootstrap clix)))

(ert-deftest init-integration/with-slow-op-timer-compiles-out-via-logx ()
  "`with-slow-op-timer' delegates to compile-time `logx-time' and compiles to `progn'."
  (require 'logx)
  (let ((slow-op-reporting nil)
        (logx-compile-time-level nil))
    (let ((expanded (macroexpand '(with-slow-op-timer "test-op" (+ 1 2)))))
      (should (equal expanded '(progn (+ 1 2))))
      (should-not (memq 'logx--emit-event (flatten-tree expanded))))))

(ert-deftest init-integration/xtd-macro-does-not-redefine-slow-op-timer ()
  "Requiring `xtd-macro' from source does not define or shadow `with-slow-op-timer'."
  (let ((xtd-dir (expand-file-name "~/src/xtdlib")))
    (skip-unless (file-directory-p xtd-dir))
    (let ((orig (symbol-function 'with-slow-op-timer))
          (load-path (cons xtd-dir load-path)))
      (load (expand-file-name "xtd-macro.el" xtd-dir) nil t)
      (should (eq (symbol-function 'with-slow-op-timer) orig)))))

(provide 'test-init-integration)
;;; test-init-integration.el ends here
