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
    (arch-elpa-register-groups)
    (arch-elpa-install-packages :sync t)))

(defun bootstrap-treesit-auto ()
  (require 'treesit-auto) (setq treesit-auto-langs (delete 'yaml treesit-auto-langs)))

(defun bootstrap-setup-custom-file ()
  (setq custom-file (sprite-state-path "custom.el")))

(defun bootstrap-schedule-maintenance ()
  (sprite-run-batch
   :run-after 60
   :interactive-only t
   :operations '((:op arch-elpa-register-groups :name "package-register")
                 (:op arch-elpa-install-packages :args (:async t) :name "package-install")
                 (:op arch-elpa-refresh-package-quickstart-async :name "package-refresh-quickstart")
                 (:op sprite-state-reload)
                 (:op builder-emacs-conf-native-compile-all))))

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

(setq arch-elpa-package-groups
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
        (install-handlers . (systemd yaml-pro pkgbuild-mode protobuf-mode cov undercover ninja-mode))
        (install . (aggressive-fill-paragraph))))

(setq sprite-state-mappings
      '((agent-shell-queue-safe-save-directory . "agent-shell/backups/")
        (agent-shell-queue-state-directory . "agent-shell/")
        (auto-save-list-file-prefix . "auto-save-list/")
        (bookmark-default-file . "bookmarks.el")
        (code-review-db-database-file . "code-review/db.sqlite")
        (code-review-log-file . "code-review/error.log")
        (dape-default-breakpoints-file . "dape-breakpoints.el")
        (denote-sync-cache-directory . "denote-sync/")
        (eshell-history-file-name . "eshell")
        (hitl-plan-directory . "hitl/")
        (magit-dash-prune-cache-dir . "magit-dash-gh-prune/")
        (magit-dash-review-directory . "diff-review/")
        (mcpkit-stats-file . "mcpkit-stats.eld")
        (org-id-locations-file . "org-id-locations.eld")
        (orgx-bulk-directory . "orgx-bulk")
        (pcache-directory . "pcache/")
        (project-list-file . "projects.el")
        (projectile-frecency-file . "projectile-frecency.eld")
        (projectile-known-projects-file . "projectile-bookmarks.eld")
        (recentf-save-file . "recentf.el")
        (request-storage-directory . "request/")
        (savehist-file . "history.el")
        (shell-maker-root-path . "shell-maker/")
        (stax-state-file . "stax/state.eld")
        (tramp-persistency-file-name . "tramp.el")
        (transient-history-file . "transient-history.el")
        (transient-values-file . "transient-values.el")
        (url-configuration-directory . "url/")))

(setq sprite-state-auto-mode-alist
      '(("\\.xml\\'" . nxml-mode)
        ("\\.path\\'" . conf-unix-mode)
        ("\\.conf\\'" . conf-unix-mode)
        ("\\.txt\\'" . markdown-mode)
        (".*mutt.*" . message-mode)))

(setq sprite-startup-operations
  '(;; Appearance is configured before the rest of the startup batch.
    (:op bootstrap-default-theme)
    (:op set-fringe-mode :args ((4 . 4)))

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
    (:op bootstrap-schedule-maintenance :interactive-only t)
    (:mode hud-modeline-mode)))

(add-hook 'after-init-hook #'bootstrap-setup-custom-file -90)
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
