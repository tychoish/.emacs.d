;;; test-setup-packages.el --- Tests for package catalogs in bootstrap.el -*- lexical-binding: t; no-byte-compile: t; -*-

(require 'ert)
(require 'seq)
(require 'bootstrap)
(require 'arch-elpa-bootstrap)

(defun test-setup-packages--get-upgrade-list ()
  "Extract package symbols from all upgrade groups in `arch-elpa-package-groups'."
  (seq-mapcat #'arch-elpa--group-packages-list
              (seq-filter (lambda (entry) (eq (arch-elpa--group-policy entry) 'upgrade))
                          arch-elpa-package-groups)))

(defun test-setup-packages--get-install-list ()
  "Extract package symbols from install groups in `arch-elpa-package-groups'."
  (seq-mapcat #'arch-elpa--group-packages-list
              (seq-filter (lambda (entry) (eq (arch-elpa--group-policy entry) 'install))
                          arch-elpa-package-groups)))

(ert-deftest setup-packages/no-duplicates-in-upgrade-list ()
  "Ensure the upgrade packages catalog has no duplicate package symbols."
  (let ((pkgs (test-setup-packages--get-upgrade-list)))
    (should pkgs)
    (should (equal pkgs (delete-dups (copy-sequence pkgs))))))

(ert-deftest setup-packages/no-duplicates-in-install-list ()
  "Ensure the install packages catalog has no duplicate package symbols."
  (let ((pkgs (test-setup-packages--get-install-list)))
    (should pkgs)
    (should (equal pkgs (delete-dups (copy-sequence pkgs))))))

(ert-deftest setup-packages/disjoint-upgrade-and-install-lists ()
  "Ensure upgrade and install package catalogs are completely disjoint."
  (let ((upgrades (test-setup-packages--get-upgrade-list))
        (installs (test-setup-packages--get-install-list)))
    (should upgrades)
    (should installs)
    (should-not (seq-intersection upgrades installs))))

(ert-deftest setup-packages/no-local-packages-in-catalogs ()
  "Ensure configuration modules local to .emacs.d/lisp are not registered with elpaish."
  (let ((upgrades (test-setup-packages--get-upgrade-list))
        (installs (test-setup-packages--get-install-list))
        (local-modules '(bootstrap setup-defaults
                         setup-modes setup-packages setup-project)))
    (dolist (mod local-modules)
      (should-not (memq mod upgrades))
      (should-not (memq mod installs)))))

(ert-deftest setup-packages/registration-integration ()
  "Ensure calling `arch-elpa-register-groups' registers all packages in arch."
  (let ((arch-elpa-packages-list nil)
        (arch-elpa-upgrade-packages-list nil)
        (upgrades (test-setup-packages--get-upgrade-list))
        (installs (test-setup-packages--get-install-list)))
    (arch-elpa-register-groups)
    ;; Upgrade packages must be in upgrade list and install list
    (should (equal arch-elpa-upgrade-packages-list upgrades))
    (dolist (pkg upgrades)
      (should (memq pkg arch-elpa-packages-list)))
    ;; Install packages must be in install list but NOT upgrade list
    (dolist (pkg installs)
      (should (memq pkg arch-elpa-packages-list))
      (should-not (memq pkg arch-elpa-upgrade-packages-list)))))

(provide 'test-setup-packages)
;;; test-setup-packages.el ends here
