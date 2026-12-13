;;; bootstrap.el --- Utilities used during emacs setup -*- lexical-binding: t; -*-

;; Author: tychoish
;; Maintainer: tychoish
;; Version: 1.0-pre
;; Package-Requires: ((emacs "24.4"))
;; Keywords: internal maint emacs startup dotemacs config
;; Homepage: https://github.com/bootstrap-.eamcs.d

;; This file is not part of GNU Emacs

;; This file is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; For a full copy of the GNU General Public License
;; see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; This package holds the functions I want to call directly during
;; start up, as well as functions useful for building configuration
;; that don't make sense to define elsewhere.  As this file needs to
;; load during startup my goal is to keep it as short as possible, and
;; acknowledging that the collection of functionality might need to be
;; slightly more eclectic than many other packages.

;;; Code:

(require 'seq)
(require 'map)
(require 'subr-x)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Forward Declarations

(declare-function sprite-run-batch "sprite-batch")
(declare-function sprite-startup-mark-complete "sprite-batch")
(declare-function sprite-startup-run "sprite-batch" (&rest args))
(declare-function sprite-state-path "sprite")
(declare-function sprite-instance-name "sprite")
(declare-function arch-elpa-install-packages "arch-elpa-bootstrap")
(declare-function arch-elpa-register-groups "arch-elpa-bootstrap" (groups))
(declare-function modus-themes-select "modus-themes")

;; Dynamic variables configured here or populated by other packages
(defvar arch-elpa-quickstart-rebuild-needed)
(defvar package-quickstart)
(defvar sprite-state-enabled-commands)
(defvar sprite-state-locks-enabled)
(defvar sprite-state-auto-save-enabled)
(defvar sprite-state-desktop-enabled)
(defvar sprite-state-desktop-deferred)
(defvar sprite-state-desktop-restore-style)
(defvar sprite-desktop-eager-count)
(defvar sprite-state-recentf-enabled)
(defvar sprite-state-mappings)
(defvar sprite-startup-operations)
(defvar sprite-instance-id)
(defvar mcpkit-instance-name-function)
(defvar cmdr-opt-in-specs)
(defvar treesit-auto-langs)
(defvar agent-shell-quota-refresh-interval)
(defvar gptel-cache)
(defvar sprite-mode-map-prefix)
(defvar sprite-state-mode-hooks)
(defvar sprite-state-auto-mode-alist)
(defvar alert-log-messages)
(defvar alert-fade-time)
(defvar ns-function-modifier)
(defvar ns-command-modifier)
(defvar ns-option-modifier)
(defvar emojify-display-style)
(defvar denote-dash-default-filter)
(defvar denote-known-keywords)
(defvar denote-explore-network-format)
(defvar diff-review-command-prefix)
(defvar agent-shell-header-style)
(defvar agent-shell-anthropic-default-session-mode-id)
(defvar agent-shell-prefer-session-resume)
(defvar modus-themes-deuteranopia)
(defvar modus-themes-common-palette-overrides)

(defvar bootstrap-package-maintenance nil
  "Operations run after startup for package maintenance.")

(defvar bootstrap-packages nil
  "Alist mapping package group names to lists of package symbols.
Groups other than `install' (or `install-only') are registered for continuous
upgrades via `arch-elpa-register-upgrade-package'.")

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Package Bootstrap
;;
;; Only what must run before any package is active lives here.  Quickstart
;; freshness belongs to `arch-elpa-bootstrap'; the startup batch, GC
;; suspension and timing report belong to `sprite-batch'.

(defun bootstrap-initialize-packages ()
  "Initialize packages from quickstart file, or perform cold bootstrap."
  (unless (condition-case nil
              (let ((load-prefer-newer nil))
                (load (file-name-sans-extension package-quickstart-file) t t))
            (error
             ;; `arch-elpa-bootstrap' is not loaded yet; its `defvar' keeps this.
             (setq arch-elpa-quickstart-rebuild-needed t)
             (let ((package-quickstart nil)
                   (package-quickstart-file
                    (make-temp-name (expand-file-name "emacs-pkg-" temporary-file-directory))))
               (package-activate-all))
             t))
    (package-activate-all)
    (unless (package-installed-p 'arch)
      (unless (bound-and-true-p package-archive-contents)
        (package-refresh-contents))
      (package-install 'arch))
    (unless (featurep 'arch-elpa-bootstrap)
      (require 'arch-elpa-bootstrap))
    (bootstrap-register-packages)
    (arch-elpa-install-packages :sync t)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; init configuration

(setq sprite-mode-map-prefix '("C-c t z" . cmdr-mode-map))
(setq sprite-state-locks-enabled t)
(setq sprite-state-auto-save-enabled t)
(setq sprite-state-desktop-enabled t)
(setq sprite-state-desktop-deferred t)
(setq sprite-state-desktop-restore-style 'staged)
(setq sprite-desktop-eager-count 1)
(setq sprite-state-recentf-enabled t)
(setq sprite-state-enabled-commands '(downcase-region narrow-to-region upcase-region list-timers list-threads dired-find-alternate-file))

(setq mcpkit-instance-name-function #'sprite-instance-name)
(setq cmdr-opt-in-specs '(defaults windows display browser docs buffers))

(setq initial-major-mode 'fundamental-mode)
(setq initial-scratch-message nil)
(setq inhibit-startup-message t)
(setq confirm-kill-processes nil)
(setq confirm-nonexistent-file-or-buffer nil)
(setq select-enable-clipboard nil)
(setq shell-command-dont-erase-buffer 'end-last-out)
(setq jit-lock-defer-time 0.2)
(setq read-process-output-max 1048576) ;; 1MB

(setq-default indicate-empty-lines t)
(setq-default truncate-lines t)
(setq-default indent-tabs-mode nil)
(setq-default cursor-in-non-selected-windows nil)

(setopt find-file-visit-truename t)

(setq window-sides-vertical t)
(setq ring-bell-function #'ignore)

(setq alert-log-messages nil)
(setq alert-fade-time 15)

(setq ns-function-modifier 'hyper) ;; darwin
(setq ns-command-modifier 'meta) ;; darwin
(setq ns-option-modifier 'super) ;; darwin

(setq frame-resize-pixelwise t)
(setq frame-inhibit-implied-resize t)

(add-to-list 'term-file-aliases '("alacritty" . "xterm"))
(add-to-list 'term-file-aliases '("ghostty" . "xterm-ghostty"))

(advice-add 'display-startup-echo-area-message :override #'ignore)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; third-party package configuration

(setq emojify-display-style 'unicode)
(setq denote-dash-default-filter '(not "journal"))
(setq denote-known-keywords '("project" "reference" "journal" "idea" "writing" "agent" "plan"))
(setq denote-explore-network-format "graphviz")

(setq diff-review-command-prefix "C-c -")
(setq agent-shell-header-style 'text)
(setq agent-shell-anthropic-default-session-mode-id "auto")
(setq agent-shell-prefer-session-resume nil) ;; prefer session/load (replay)
(setq agent-shell-quota-refresh-interval 300)
(setq gptel-cache '(system tool))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; state -- setup desktop/bookmarks/savehist
;; hooks -- these run incrementally and lazily by sprite in `after-init-hook'

(setq sprite-state-mappings
      '((project-list-file . "projects.el")
        (bookmark-default-file . "bookmarks.el")
        (tramp-persistency-file-name . "tramp.el")
        (transient-history-file . "transient-history.el")
        (transient-values-file . "transient-values.el")
        (recentf-save-file . "recentf.el")
        (org-id-locations-file . "org-id-locations.eld")
        (savehist-file . "history.el")
        (dape-default-breakpoints-file . "dape-breakpoints.el")
        (code-review-db-database-file . "code-review/db.sqlite")
        (shell-maker-root-path . "shell-maker/")
        (pcache-directory . "pcache/")
        (agent-shell-queue-state-directory . "agent-shell/")
        (agent-shell-queue-safe-save-directory . "agent-shell/backups/")
        (auto-save-list-file-prefix . "auto-save-list/")
        (hitl-plan-directory . "hitl/")
        (magit-dash-prune-cache-dir . "magit-dash-gh-prune/")
        (magit-dash-review-directory . "diff-review/")
        (mcpkit-stats-file . "mcpkit-stats.eld")
        (stax-state-file . "stax/state.eld")
        (request-storage-directory . "request/")
        (orgx-bulk-directory . "orgx-bulk")
        (url-configuration-directory . "url/")
        (denote-sync-cache-directory . "denote-sync/")
        (code-review-log-file . "code-review/error.log")
        (eshell-history-file-name . "eshell")
        (projectile-known-projects-file . "projectile-bookmarks.eld")
        (projectile-frecency-file . "projectile-frecency.eld")))

(setq sprite-state-auto-mode-alist
      '(("\\.xml\\'" . nxml-mode)
        ("\\.rst\\'" . rst-mode)
        ("\\.tex\\'" . LaTeX-mode)
        ("\\.service\\'" . conf-unix-mode)
        ("\\.timer\\'" . conf-unix-mode)
        ("\\.target\\'" . conf-unix-mode)
        ("\\.mount\\'" . conf-unix-mode)
        ("\\.automount\\'" . conf-unix-mode)
        ("\\.slice\\'" . conf-unix-mode)
        ("\\.socket\\'" . conf-unix-mode)
        ("\\.path\\'" . conf-unix-mode)
        ("\\.conf\\'" . conf-unix-mode)
        ("\\.mdwn\\'" . markdown-mode)
        ("\\.md\\'" . markdown-mode)
        ("\\.markdown\\'" . markdown-mode)
        ("\\.txt\\'" . markdown-mode)
        (".*mutt.*" . message-mode)))

(setq sprite-startup-operations
  '(;; Appearance is configured before the rest of the startup batch.
    (:op bootstrap-default-theme)
    (:op bootstrap-set-up-fringe-mode)

    ;; State paths, primary keymaps, and completion history come next.
    (:mode sprite-state-global-mode)
    (:mode cmdr-mode)
    (:mode cmdr-frame-mode)
    (:op cmdr-spec-discover)

    (:mode delete-selection-mode)

    ;; Programming and project integrations before restoring buffers.
    (:mode eglox-global-mode)
    (:mode chex-global-mode)

    ;; Note-taking and core integrations precede desktop restoration.
    (:mode orgx-global-mode)
    (:mode global-auto-revert-mode)
    (:mode minaid-mode)
    (:op sprite-state-start-desktop)
    (:mode sprite-mode)
    (:mode stax-global-mode)
    (:op bootstrap-setup-builder)
    (:op bootstrap-schedule-maintenance)
    (:mode hud-modeline-mode)))

(setq bootstrap-package-maintenance
      '(bootstrap-register-packages
        bootstrap-ensure-packages-installed
        arch-elpa-refresh-package-quickstart-async
        sprite-state-reload
        builder-emacs-conf-native-compile-all))

(setq bootstrap-packages
      '((agent-shell-libs . (acp shell-maker))
        (agent-shell . (agent-shell agent-shell-notifications agent-shell-queue agent-shell-workflow))
        (emax-core-libs . (sprite annotated-completing-read dashux clix logx gen xtdlib mcpkit))
        (text-rendering . (overmark modus-themes))
        (emax-applications . (arch builder magit-dash elpaish elpaish-keyring hitl telega-bot hud-modeline stax))
        (deltas . (magit code-review diff-review))
        (dev-tools . (eglot-test-at-point org-docsgen))
        (emax-customization . (orgx grepx cmdr mailx minaid eglox chex telegax))
        (robot-tools . (gptel-pup tailscale ollama-tailnet sprite-mcp gptel gptel-agent gptel-aibo))
        (completion . (cape orderless marginalia consult corfu tempel vertico))
        (checking . (flycheck flycheck-aspell flycheck-vale flyspell-correct consult-flyspell consult-flycheck))
        (denote . (denote denote-convert denote-dash denote-mcp denote-sync denote-tree))
        ;; the following are not upgraded in the usual upgrade batch
        (install-libs . (async alert wgrep treesit-auto))
        (install-apps . (eat telega dape docker ollama journalctl-mode slime popper anzu))
        (install-org . (ob-go ob-mermaid ob-rust ox-gist ox-hugo ox-leanpub ox-rst org-contrib toc-org))
        (install-icons . (emojify nerd-icons nerd-icons-corfu nerd-icons-completion nerd-icons-xref nerd-icons-dired))
        (install-completion . (consult-denote consult-eglot embark-consult eglot-tempel tempel-collection))
        (install-denote . (denote-explore denote-journal-capture denote-markdown denote-sequence denote-silo))
        (install-git . (gist git-link magit-gh revbufs))
        (install-handlers . (yaml-pro pkgbuild-mode protobuf-mode cov undercover ninja-mode))
        (install . (aggressive-fill-paragraph))))

(defun bootstrap-treesit-auto () (require 'treesit-auto) (setq treesit-auto-langs (delete 'yaml treesit-auto-langs)))
(defun bootstrap-setup-custom-file () (setq custom-file (sprite-state-path "custom.el")))
(defun bootstrap-ensure-packages-installed () (arch-elpa-install-packages :async t))
(defun bootstrap-register-packages () (arch-elpa-register-groups bootstrap-packages))
(defun bootstrap-set-up-fringe-mode () (set-fringe-mode (if (equal sprite-instance-id "hud") 0 '(4 . 4))))
(defun bootstrap-schedule-maintenance () (unless noninteractive (sprite-run-batch :run-after 300 :operations bootstrap-package-maintenance)))
(defun bootstrap-setup-builder () (advice-add 'builder--get-candidates :before #'bootstrap-load-builder-tasks))
(defun bootstrap-load-builder-tasks (&rest _) (require 'builder-tasks) (advice-remove 'builder--get-candidates #'bootstrap-load-builder-tasks))

(add-hook 'after-init-hook #'bootstrap-setup-custom-file -90)
(defun bootstrap-set-gc-thresholds ()
  "Set the steady-state GC thresholds that `sprite-startup-run' restores later.
The default 800 KB threshold collects thousands of times in a long session."
  (setq gc-cons-threshold (* 128 1024 1024))
  (setq gc-cons-percentage 0.2))

(add-hook 'emacs-startup-hook #'bootstrap-set-gc-thresholds 90)
(add-hook 'emacs-startup-hook #'sprite-startup-mark-complete 97)
(add-hook 'emacs-startup-hook #'sprite-startup-run 98)
(add-to-list 'major-mode-remap-alist '(yaml-ts-mode . yaml-mode))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Personal appearance policy

(defun bootstrap-default-theme ()
  (setq modus-themes-deuteranopia t)
  (setq modus-themes-common-palette-overrides
        '((border-mode-line-active bg-mode-line-active)
          (border-mode-line-inactive bg-mode-line-inactive)
          (message-separator bg-main)))
  (modus-themes-select 'modus-operandi))

(provide 'bootstrap)
;;; bootstrap.el ends here
