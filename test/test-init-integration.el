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
  (should-not (memq #'sprite-state-set-up-custom-file after-init-hook))
  (should (equal custom-file (sprite-state-path "custom.el")))
  (should (memq #'cmdr-frame-apply-silent-startup after-init-hook)))

(ert-deftest init-integration/core-packages-load ()
  "Core packages the config depends on can be required from the load path."
  (seq-do (lambda (feature) (should (require feature)))
          '(sprite cmdr arch-elpa-bootstrap clix)))

(ert-deftest init-integration/no-with-slow-op-timer ()
  "Legacy `with-slow-op-timer' is removed from `early-init.el'."
  (let ((early (expand-file-name "early-init.el" user-emacs-directory)))
    (should-not (equal (symbol-file 'with-slow-op-timer 'defun) early))
    (with-temp-buffer
      (insert-file-contents early)
      (should-not (re-search-forward "with-slow-op-timer\\|slow-op-reporting\\|slow-op-threshold" nil t)))))

(ert-deftest init-integration/init-compiles-zero-cost-logx-by-default ()
  "Compiling `init.el' in normal mode emits zero `logx' timing calls."
  (require 'logx)
  (require 'early-init (expand-file-name "early-init" user-emacs-directory))
  (skip-unless (equal (let ((logx-compile-time-level nil))
                        (macroexpand '(logx-time (:level :debug :compile-only t :msg "x") 1)))
                      '(progn 1)))
  (let* ((tmp-el (make-temp-file "init-compile-check-" nil ".el"))
         (tmp-elc (concat tmp-el "c"))
         (logx-compile-time-level nil))
    (unwind-protect
        (progn
          (copy-file (expand-file-name "init.el" user-emacs-directory) tmp-el t)
          (byte-compile-file tmp-el)
          (should (file-exists-p tmp-elc))
          (with-temp-buffer
            (insert-file-contents tmp-elc)
            (should-not (re-search-forward "logx--emit-event\\|logx--level-enabled-p\\|with-slow-op-timer" nil t))))
      (when (file-exists-p tmp-el) (delete-file tmp-el))
      (when (file-exists-p tmp-elc) (delete-file tmp-elc)))))

(ert-deftest init-integration/quickstart-fallback-binds-dynamically ()
  "Quickstart fallback binds `package-quickstart-file' dynamically so activation succeeds."
  (let* ((emacs (expand-file-name invocation-name invocation-directory))
         (eval-form
          (prin1-to-string
           `(progn
              (setq user-emacs-directory ,(expand-file-name user-emacs-directory))
              (load ,(expand-file-name "early-init.el" user-emacs-directory) nil t)
              (advice-add
               #'load :around
               (lambda (fn file &rest args)
                 (if (and (stringp file)
                          (string-match-p "package-quickstart" file))
                     (error "Simulated corrupt quickstart")
                   (apply fn file args))))
              (load ,(expand-file-name "init.el" user-emacs-directory) nil t)
              (prin1 (list (fboundp 'cmdr-mode)
                           (fboundp 'cmdr-theme-mode)
                           (fboundp 'cmdr-frame-mode)
                           (fboundp 'cmdr-spec-discover)
                           (fboundp 'cmdr-frame-apply-silent-startup)))))))
    (with-temp-buffer
      (let ((exit-code (call-process emacs nil t nil "--batch" "-Q" "--eval" eval-form)))
        (should (= exit-code 0))
        (let ((output (buffer-string)))
          (should-not (string-match-p "Defining as dynamic an already lexical var" output))
          (should-not (string-match-p "Missing .*lexical-binding.* cookie" output))
          (goto-char (point-max))
          (backward-sexp 1)
          (should (equal (read (current-buffer)) '(t t t t t))))))))

(ert-deftest init-integration/timing-cli-flags-registered ()
  "`--with-init-timing' is registered and `--with-slow-op-timing' is removed."
  (require 'clix)
  (should (equal (nth 1 (assq 'init-timing clix--entries)) "--with-init-timing"))
  (should-not (assq 'slow-op-timing clix--entries)))

(ert-deftest init-integration/with-init-timing-captures-early-events ()
  "`with-init-timing' captures `'init' phase durations when enabled."
  (require 'logx)
  (let ((bootstrap--init-timing-enabled t)
        (bootstrap--init-timing-events nil)
        (logx-category-levels nil)
        (received nil))
    (logx-register-subscriber 'init-timing-test-sub (lambda (ev) (push ev received)))
    (unwind-protect
        (progn
          (eval '(with-init-timing 'test-phase "testing early timing" (+ 1 2)))
          (should (= (length bootstrap--init-timing-events) 1))
          (bootstrap-flush-init-timing)
          (should-not bootstrap--init-timing-events)
          (should (= (length received) 1))
          (let ((ev (car received)))
            (should (eq (plist-get ev :cat) 'init))
            (should (equal (plist-get ev :msg) "testing early timing"))
            (should (eq (plist-get (plist-get ev :data) :phase) 'test-phase))
            (should (numberp (plist-get (plist-get ev :data) :duration_s)))))
      (logx-unregister-subscriber 'init-timing-test-sub))))

(provide 'test-init-integration)
;;; test-init-integration.el ends here
