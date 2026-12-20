;;; test-startup-state-ordering.el --- Early state ordering & isolation tests -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Tests that `bootstrap-initialize-packages' and `sprite-state-configure'
;; configure instance state paths before quickstart or cold package
;; activation consumers run, without starting persistence modes or
;; timers early, and without writing to the real `user-emacs-directory'.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'package)

(defvar hitl-plan-directory)
(defvar projectile-known-projects-file)
(defvar projectile-frecency-file)
(defvar recentf-save-file)
(defvar savehist-file)
(defvar sprite-instance-id)
(defvar sprite-cli-instance-id)
(defvar sprite--system-name-cached)
(defvar sprite-state-layout)
(defvar sprite--established-instance-root)
(defvar sprite--established-state-layout)
(defvar sprite-state--established-state-root)
(defvar sprite-state-global-mode)
(defvar sprite-state--active)
(defvar sprite-state--desktop-timer)
(defvar sprite-state--recentf-timer)
(defvar sprite-state-desktop-enabled)
(defvar sprite-state-recentf-enabled)
(defvar arch-elpa-package-groups)
(defvar arch-elpa-quickstart-rebuild-needed)
(defvar lock-file-name-transforms)
(defvar auto-save-file-name-transforms)
(defvar backup-directory-alist)
(defvar sprite-state-locks-enabled)
(defvar sprite-state-auto-save-enabled)
(defvar sprite-state-mappings)
(declare-function sprite-state-configure "sprite-state" ())
(declare-function bootstrap-initialize-packages "init" ())
(declare-function sprite-instance-name "sprite" ())

(defconst startup-ordering-test--consumer-vars
  '(hitl-plan-directory
    projectile-known-projects-file
    projectile-frecency-file
    recentf-save-file
    savehist-file
    custom-file)
  "Consumer path variables verified by startup ordering tests.")

(defmacro startup-ordering-test/with-temp-emacs-dir (&rest body)
  "Run BODY with an isolated temporary `user-emacs-directory' and state."
  (declare (indent 0) (debug t))
  `(let* ((tmp-home (file-name-as-directory (make-temp-file "emacs-startup-ord-" t)))
          (user-emacs-directory tmp-home)
          (package-user-dir (expand-file-name "elpa" tmp-home))
          (package-quickstart-file (expand-file-name "state/package-quickstart.el" tmp-home))
          (package-alist nil)
          (package-activated-list nil)
          (command-line-args (copy-sequence command-line-args))
          (sprite-instance-id nil)
          (sprite-cli-instance-id nil)
          (sprite--system-name-cached "testhost")
          (sprite-state-layout 'flat)
          (sprite--established-instance-root nil)
          (sprite--established-state-layout nil)
          (sprite-state--established-state-root nil)
          (sprite-state-global-mode nil)
          (sprite-state--active nil)
          (sprite-state--desktop-timer nil)
          (sprite-state--recentf-timer nil)
          (sprite-state-desktop-enabled nil)
          (sprite-state-recentf-enabled nil)
          (sprite-state-locks-enabled nil)
          (sprite-state-auto-save-enabled nil)
          (saved-consumers
           (mapcar (lambda (sym)
                     (list sym (default-boundp sym)
                           (and (default-boundp sym) (default-value sym))))
                   startup-ordering-test--consumer-vars))
          (lock-file-name-transforms lock-file-name-transforms)
          (auto-save-file-name-transforms auto-save-file-name-transforms)
          (backup-directory-alist backup-directory-alist)
          (arch-elpa-quickstart-rebuild-needed nil)
          (process-environment (copy-sequence process-environment)))
     (setenv "SPRITE_INSTANCE_DIRECTORY" nil)
     (setenv "SPRITE_STATE_LAYOUT" nil)
     (unwind-protect
         (progn ,@body)
       (dolist (entry saved-consumers)
         (pcase-let ((`(,sym ,was-bound ,val) entry))
           (if was-bound
               (set-default sym val)
             (makunbound sym))))
       (when (timerp sprite-state--desktop-timer)
         (cancel-timer sprite-state--desktop-timer))
       (when (timerp sprite-state--recentf-timer)
         (cancel-timer sprite-state--recentf-timer))
       (delete-directory tmp-home t))))

(defun startup-ordering-test--seed-unconfigured-consumers ()
  "Set unconfigured sentinel defaults for all consumer path variables."
  (dolist (pair '((hitl-plan-directory . "/unconfigured/hitl-plans/")
                  (projectile-known-projects-file . "/unconfigured/projectile-bookmarks.eld")
                  (projectile-frecency-file . "/unconfigured/projectile-frecency.eld")
                  (recentf-save-file . "/unconfigured/recentf")
                  (savehist-file . "/unconfigured/history")
                  (custom-file . "/unconfigured/init.el")))
    (set-default (car pair) (cdr pair))))

(defun startup-ordering-test--snapshot-consumers ()
  "Return alist of current consumer path defaults."
  (mapcar (lambda (sym)
            (cons sym (and (default-boundp sym) (default-value sym))))
          startup-ordering-test--consumer-vars))

(defun startup-ordering-test--assert-scoped (snapshot expected-state-dir)
  "Assert every consumer path in SNAPSHOT lives under EXPECTED-STATE-DIR."
  (dolist (entry snapshot)
    (let ((sym (car entry))
          (val (cdr entry)))
      (should (stringp val))
      (should (string-prefix-p expected-state-dir (expand-file-name val)))
      (should-not (string-match-p "/\\.emacs\\.d/\\(history\\|recentf\\|hitl\\|projectile\\)" val))
      (ignore sym))))

(ert-deftest startup-ordering/quickstart-sees-final-paths-before-consumers ()
  "Quickstart initialization sets scoped paths before package consumers run."
  (startup-ordering-test/with-temp-emacs-dir
    (startup-ordering-test--seed-unconfigured-consumers)
    (let ((loaded nil)
          (qs-base (file-name-sans-extension package-quickstart-file)))
      (make-directory (file-name-directory package-quickstart-file) t)
      (cl-letf (((symbol-function 'load)
                 (lambda (file &rest _)
                   (when (equal file qs-base)
                     (setq loaded t))
                   t)))
        (bootstrap-initialize-packages)
        (should loaded)
        (startup-ordering-test--assert-scoped
         (startup-ordering-test--snapshot-consumers)
         (expand-file-name "state/" tmp-home))
        (should-not sprite-state-global-mode)
        (should-not sprite-state--desktop-timer)
        (should-not sprite-state--recentf-timer)))))

(ert-deftest startup-ordering/cold-activation-sees-final-paths-before-consumers ()
  "Cold bootstrap configures scoped paths before `arch-elpa-bootstrap' consumers run."
  (startup-ordering-test/with-temp-emacs-dir
    (startup-ordering-test--seed-unconfigured-consumers)
    (let ((observed nil)
          (groups-seen nil))
      (cl-letf (((symbol-function 'package-install) #'ignore)
                ((symbol-function 'package-activate-all) #'ignore)
                ((symbol-function 'arch-elpa-register-groups)
                 (lambda ()
                   (setq groups-seen arch-elpa-package-groups)
                   (setq observed (startup-ordering-test--snapshot-consumers))))
                ((symbol-function 'arch-elpa-install-packages) #'ignore))
        (bootstrap-initialize-packages)
        (should observed)
        (should groups-seen)
        (startup-ordering-test--assert-scoped
         observed (expand-file-name "state/" tmp-home))
        (should-not sprite-state-global-mode)
        (should-not sprite-state--desktop-timer)))))

(ert-deftest startup-ordering/missing-sprite-fails-visibly-before-consumers ()
  "When Sprite is unavailable, setup fails visibly before consumers activate."
  (startup-ordering-test/with-temp-emacs-dir
    (should (fboundp 'sprite-state-configure))
    (let ((arch-loaded nil))
      (cl-letf (((symbol-function 'sprite-state-configure)
                 (lambda (&rest _)
                   (error "Cannot open load file: sprite-state")))
                ((symbol-function 'package-install) #'ignore)
                ((symbol-function 'package-activate-all) #'ignore)
                ((symbol-function 'arch-elpa-register-groups)
                 (lambda () (setq arch-loaded t)))
                ((symbol-function 'arch-elpa-install-packages) #'ignore))
        (should-error (bootstrap-initialize-packages))
        (should-not arch-loaded)))))

(ert-deftest startup-ordering/identity-precedence-cli-id-daemon-and-solo ()
  "Early identity setup honors daemon > pre-set CLI id > solo."
  (startup-ordering-test/with-temp-emacs-dir
    ;; 1. Pre-set `sprite-cli-instance-id' without daemon sets instance ID.
    (let ((sprite-instance-id nil)
          (sprite-cli-instance-id "agent-one")
          (sprite--established-instance-root nil)
          (sprite--established-state-layout nil)
          (sprite-state--established-state-root nil))
      (cl-letf (((symbol-function 'daemonp) (lambda () nil)))
        (sprite-state-configure)
        (should (equal (sprite-instance-name) "agent-one"))
        ;; Repeated identical setup is idempotent.
        (sprite-state-configure)
        (should (equal (sprite-instance-name) "agent-one"))))
    ;; 2. Named daemon overrides `sprite-cli-instance-id'.
    (let ((sprite-instance-id nil)
          (sprite-cli-instance-id "ignored-id")
          (sprite--established-instance-root nil)
          (sprite--established-state-layout nil)
          (sprite-state--established-state-root nil))
      (cl-letf (((symbol-function 'daemonp) (lambda () "work"))
                ((symbol-function 'setenv) #'ignore))
        (sprite-state-configure)
        (should (equal (sprite-instance-name) "work"))))
    ;; 3. Solo fallback when neither daemon nor `sprite-cli-instance-id' is set.
    (let ((sprite-instance-id nil)
          (sprite-cli-instance-id nil)
          (sprite--established-instance-root nil)
          (sprite--established-state-layout nil)
          (sprite-state--established-state-root nil))
      (cl-letf (((symbol-function 'daemonp) (lambda () nil)))
        (sprite-state-configure)
        (should (equal (sprite-instance-name) "solo"))))))

(provide 'test-startup-state-ordering)
;;; test-startup-state-ordering.el ends here