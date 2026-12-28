;;; init.el --- Package activation and configuration entry point -*- lexical-binding: t; -*-

;;; Commentary:

;; This is a simple, but complete configuration, with a focus on
;; usability and fast start up times.

;;; Code:

(with-gc-suppressed
 (with-init-timing 'all "<init> [site] all"
   (with-init-timing 'package-init "<init> [local] [package] initialization"
     (setq package-archives
           '(("melpa" . "https://melpa.org/packages/")
             ("elpaish" . "https://tychoish.github.io/elpaish/snapshot/")
             ("nongnu" . "https://elpa.nongnu.org/nongnu/")
             ("gnu" . "https://elpa.gnu.org/packages/")))

     (setq package-quickstart-file (expand-file-name "state/package-quickstart.el" user-emacs-directory))
     (setq package-archive-priorities '(("elpaish" . 100) ("melpa" . 99) ("nongnu" . 50) ("gnu" . 25)))
     (setq sprite-state-locks-enabled t)
     (setq sprite-state-auto-save-enabled t)

     (setq arch-elp-package-groups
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
             (install-handlers . (systemd yaml-pro pkgbuild-mode protobuf-mode cov undercover ninja-mode eliscript-mode))
             (install . (aggressive-fill-paragraph))))

     (defun bootstrap-initialize-packages ()
       "Initialize packages from quickstart or cold bootstrap, configuring state."
       (dlet ((warning-inhibit-types
               (cons '(files missing-lexbind-cookie)
                     (bound-and-true-p warning-inhibit-types))))
         (if (condition-case nil
                 (let ((load-prefer-newer nil))
                   (load (file-name-sans-extension package-quickstart-file) t t))
               (error
                ;; `arch-elp-bootstrap' is not loaded yet; its `defvar' keeps this.
                (setq arch-elp-quickstart-rebuild-needed t)
                (dlet ((package-quickstart-file (make-temp-name (expand-file-name "emacs-pkg-" temporary-file-directory))))
                  (package-activate-all))
                t))
             ;; then
             (sprite-state-configure)
           ;; else
           (package-activate-all)
           (package-install 'arch)
           (sprite-state-configure)
           (arch-elp-register-groups)
           (arch-elp-install-packages :sync t))))

     (bootstrap-initialize-packages))

   (with-init-timing 'config "<init> [bootstrap] apply configuration"
     (setq sprite-state-desktop-enabled t)
     (setq sprite-state-desktop-deferred t)
     (setq sprite-state-desktop-restore-style 'staged)
     (setq sprite-desktop-eager-count 1)
     (setq sprite-state-recentf-enabled t)
     (setq sprite-state-enabled-commands '(downcase-region narrow-to-region upcase-region list-timers list-threads dired-find-alternate-file))

     (setq mcpkit-instance-name-function #'sprite-instance-name)
     (setq cmdr-opt-in-specs '(defaults windows display browser docs buffers))
     (setq cmdr-frame-silent-startup t)
     (setq cmdr-theme-compile t)

     ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
     ;; third-party package configuration

     (setq-default indicate-empty-lines t)
     (setq-default indent-tabs-mode nil)

     (setq alert-log-messages nil)
     (setq alert-fade-time 15)

     (setq denote-dash-default-filter '(not "journal"))
     (setq denote-known-keywords '("project" "reference" "journal" "idea" "writing" "agent" "plan"))
     (setq denote-explore-network-format "graphviz")
     (setq denote-tree-reseq-confirmation 'hitl)

     (setq agent-shell-header-style 'text)
     (setq agent-shell-anthropic-default-session-mode-id "auto")
     (setq agent-shell-prefer-session-resume nil) ;; prefer session/load (replay)
     (setq agent-shell-quota-refresh-interval 300)
     (setq agent-shell-inhibit-system-sleep nil) ;; avoid D-Bus timeouts over SSH/terminal
     (setq gptel-cache '(system tool))

     ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
     ;; state -- setup desktop/bookmarks/savehist
     ;; hooks -- these run incrementally and lazily by sprite in `after-init-hook'

     (setq sprite-state-auto-mode-alist
           '(("\\.path\\'" . conf-unix-mode)
             ("\\.conf\\'" . conf-unix-mode)
             ("\\.txt\\'" . markdown-mode)
             (".*mutt.*" . message-mode)))

     (setq sprite-startup-operations
           '(;; Appearance is configured before the rest of the startup batch.
             (:mode cmdr-theme-mode)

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
             (:mode minaid-mode)
             (:op sprite-state-start-desktop)
             (:mode sprite-mode)
             (:mode stax-global-mode)
             (:form (sprite-run-batch
                     :run-after 30
                     :interactive-only t
                     :operations '((:op global-auto-revert-mode :args (1) :name "auto-revert")
                                   (:op arch-elp-register-groups :name "package-register")
                                   (:op arch-elp-install-packages :args (:async t) :name "package-install")
                                   (:op arch-elp-refresh-package-quickstart-async :name "package-refresh-quickstart")
                                   (:op sprite-state-reload)
                                   (:op builder-emacs-conf-native-compile-all)))
                    :name "interactive-session-setup"
                    :interactive-only t)
             (:mode hud-modeline-mode)))

     (add-hook 'after-init-hook #'cmdr-frame-apply-silent-startup -90)
     (add-hook 'emacs-startup-hook #'sprite-startup-mark-complete 97)
     (add-hook 'emacs-startup-hook #'sprite-startup-run 98))

   ;; load the user/*.el files
   (with-init-timing 'user-conf "<init> [user] load files"
     (sprite-state-load-site-conf-from-directory))))

(provide 'init)
;;; init.el ends here
