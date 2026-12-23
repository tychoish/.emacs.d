;;; test-setup-packages.el --- Tests for package catalogs -*- lexical-binding: t; no-byte-compile: t; -*-

(require 'ert)
(require 'seq)
(require 'arch-elp-bootstrap)

(defun test-setup-packages--get-upgrade-list ()
  "Extract package symbols from all upgrade groups in `arch-elp-package-groups'."
  (seq-mapcat #'arch-elp--group-packages-list
              (seq-filter (lambda (entry) (eq (arch-elp--group-policy entry) 'upgrade))
                          arch-elp-package-groups)))

(defun test-setup-packages--get-install-list ()
  "Extract package symbols from install groups in `arch-elp-package-groups'."
  (seq-mapcat #'arch-elp--group-packages-list
              (seq-filter (lambda (entry) (eq (arch-elp--group-policy entry) 'install))
                          arch-elp-package-groups)))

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
  "Ensure calling `arch-elp-register-groups' registers all packages in arch."
  (let ((arch-elp-packages-list nil)
        (arch-elp-upgrade-packages-list nil)
        (upgrades (test-setup-packages--get-upgrade-list))
        (installs (test-setup-packages--get-install-list)))
    (arch-elp-register-groups)
    ;; Upgrade packages must be in upgrade list and install list
    (should (equal arch-elp-upgrade-packages-list upgrades))
    (dolist (pkg upgrades)
      (should (memq pkg arch-elp-packages-list)))
    ;; Install packages must be in install list but NOT upgrade list
    (dolist (pkg installs)
      (should (memq pkg arch-elp-packages-list))
      (should-not (memq pkg arch-elp-upgrade-packages-list)))))

(provide 'test-setup-packages)
;;; test-setup-packages.el ends here
