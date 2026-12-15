;;; test-setup-modes.el --- Mode configuration tests -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Verify state associations and package-owned mode hooks.

;;; Code:

(require 'ert)
(require 'cmdr-ecosystem)
(require 'cmdr-integrations)
(require 'cmdr-defaults)
(require 'seq)
(require 'sprite-state)

(defvar dired-mode-hook)
(defvar sqlite-mode-hook)
(defvar LaTeX-mode-hook)

(ert-deftest setup-modes/direct-settings-configured ()
  "Ensure mode remaps, terminal aliases, associations, and hooks are registered."
  (require 'eglox-global)
  (require 'cmdr-frame)
  (should eglox-prefer-legacy-yaml-mode)
  (should (equal (cdr (assoc "alacritty" cmdr-frame-term-file-aliases)) "xterm"))
  (should (equal (cdr (assoc "ghostty" cmdr-frame-term-file-aliases)) "xterm-ghostty"))
  (should (eq (cdr (assoc "\\.xml\\'" sprite-state-auto-mode-alist)) 'nxml-mode))
  (should (eq (cdr (assoc "\\.path\\'" sprite-state-auto-mode-alist)) 'conf-unix-mode))
  (should (eq (cdr (assoc "\\.conf\\'" sprite-state-auto-mode-alist)) 'conf-unix-mode))
  (should (eq (cdr (assoc "\\.txt\\'" sprite-state-auto-mode-alist)) 'markdown-mode))
  (should-not (assoc "\\.service\\'" sprite-state-auto-mode-alist))
  (should (eq (alist-get 'dired-mode-hook (cmdr-spec-hooks (cmdr-spec-get 'dired-icons)))
              'nerd-icons-dired-mode))
  (should (eq (alist-get 'minibuffer-setup-hook (cmdr-spec-hooks (cmdr-spec-get 'nerd-icons-completion)))
              'cmdr-nerd-icons-completion-setup))
  (should (eq (alist-get 'sqlite-mode-hook (cmdr-spec-hooks (cmdr-spec-get 'sqlite-extras)))
              'sqlite-extras-minor-mode))
  (should (eq (alist-get 'LaTeX-mode-hook (cmdr-spec-hooks (cmdr-spec-get 'latex)))
              'cmdr-latex-setup)))

(ert-deftest setup-modes/registration-preserves-existing-entries ()
  "Ensure registration functions merge without overriding unrelated entries."
  (let ((sprite-state-global-mode nil)
        (sprite-state-auto-mode-alist '(("\\.custom\\'" . custom-mode)))
        (sprite-state-mode-hooks '((custom-mode-hook . custom-fn)
                                   (dired-mode-hook . pre-dired-fn))))
    (sprite-state-register-auto-modes '(("\\.txt\\'" . markdown-mode)))
    (sprite-state-register-mode-hooks '((dired-mode-hook . nerd-icons-dired-mode)))
    (should (eq (cdr (assoc "\\.custom\\'" sprite-state-auto-mode-alist)) 'custom-mode))
    (should (eq (cdr (assoc "\\.txt\\'" sprite-state-auto-mode-alist)) 'markdown-mode))
    (should (eq (cdr (assq 'custom-mode-hook sprite-state-mode-hooks)) 'custom-fn))
    (should (equal (cdr (assq 'dired-mode-hook sprite-state-mode-hooks))
                   '(pre-dired-fn nerd-icons-dired-mode)))))

(ert-deftest setup-modes/initialize-merges-auto-mode-alist-and-hooks ()
  "Initialize state associations and package-owned hooks before buffers open."
  (let ((auto-mode-alist '(("\\.txt\\'" . text-mode)))
        (dired-mode-hook nil)
        (sqlite-mode-hook nil)
        (LaTeX-mode-hook nil)
        (sprite-state--owned-hooks nil)
        (cmdr-spec--owned-hooks nil))
    (unwind-protect
        (progn
          (sprite-state-modes-initialize)
          (sprite-state--add-hooks)
          (cmdr-spec-install 'dired-icons)
          (cmdr-spec-install 'sqlite-extras)
          (cmdr-spec-install 'latex)
          (should (eq (cdr (assoc "\\.txt\\'" auto-mode-alist)) 'markdown-mode))
          (should (memq 'nerd-icons-dired-mode dired-mode-hook))
          (should (memq 'sqlite-extras-minor-mode sqlite-mode-hook))
          (should (memq 'cmdr-latex-setup LaTeX-mode-hook)))
      (sprite-state--remove-hooks)
      (cmdr-spec-remove-hooks))))

(provide 'test-setup-modes)
;;; test-setup-modes.el ends here
