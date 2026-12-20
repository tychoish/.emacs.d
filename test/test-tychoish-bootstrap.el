;;; test-bootstrap.el --- ERT tests for startup and config helpers -*- lexical-binding: t; no-byte-compile: t; -*-

;; Run inside a live Emacs session with full config loaded:
;;   M-x ert RET t RET
;; or filtered:
;;   (ert "^bootstrap/")

(require 'ert)
(require 'cmdr-ecosystem)
(require 'cmdr-integrations)
(require 'cmdr-defaults)
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'test-helper)
(require 'sprite)
(require 'overmark)
(require 'cl-lib)
(require 'eglox-project)
(require 'arch-elpa-bootstrap)
(require 'cmdr-ecosystem)
(require 'cmdr-integrations)

(defvar org-directory)
(defvar denote-directory)
(defvar denote-journal-directory)
(defvar denote-explore-network-directory)
(defvar deft-directory)
(defvar treesit-auto-langs)
(defvar cmdr-spec-agent-shell-activate-hook)
(defvar cmdr-spec-gptel-activate-hook)
(defvar modus-themes-deuteranopia)
(defvar savehist-file)
(defvar savehist-timer)
(defvar recentf-save-file)
(defvar projectile-known-projects-file)
(defvar projectile-frecency-file)
(defvar hitl-plan-directory)
(defvar sprite-state--desktop-timer)
(defvar sprite-state--recentf-timer)
(defvar sprite-state-layout)
(defvar sprite--established-instance-root)
(defvar sprite--established-state-layout)
(defvar sprite-state--established-state-root)
(defvar treesit-auto-install-grammar)

(defconst bootstrap-cache--buffer-name " bootstrap-cache-buffer")

(defun bootstrap-test/startup-functions ()
  "Return configured startup functions with mode and op entries unwrapped."
  (seq-map (lambda (entry)
             (if (and (consp entry) (memq (car entry) '(:mode :op)))
                 (cadr entry)
               entry))
           sprite-startup-operations))


(ert-deftest bootstrap/magit-dash-prune-configuration ()
  "Configure the current Magit Dash prefetch hook and cache variable."
  (require 'sprite-state)
  (should (memq 'magit-dash-prune-lazy-prefetch
                (ensure-list (alist-get 'magit-status-mode-hook
                                        (cmdr-spec-hooks (cmdr-spec-get 'magit-dash-prefetch))))))
  (should (fboundp 'magit-dash-prune-lazy-prefetch))
  (should (equal (alist-get 'magit-dash-prune-cache-dir sprite-state-mappings)
                 "magit-dash-gh-prune/")))

(ert-deftest bootstrap/magit-status-sections-preserve-defaults ()
  "Custom status sections must not prevent Magit's defaults from loading."
  (require 'magit-status)
  (cmdr-magit-status-setup)
  (should (eq (alist-get 'magit-status-mode-hook
                         (cmdr-spec-hooks (cmdr-spec-get 'magit)))
              'cmdr-magit-status-setup))
  (should-not (assq 'magit-status-sections-hook sprite-state-mode-hooks))
  (seq-do (lambda (section)
            (should (memq section magit-status-sections-hook)))
          '(magit-insert-status-headers magit-insert-unstaged-changes
            magit-insert-staged-changes magit-insert-worktrees
            magit-insert-modules)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; sprite-resolve-instance-id

(ert-deftest bootstrap/resolve-instance-id-daemon-t ()
  "Returns \"primary\" when daemonp returns t."
  (with-current-buffer (get-buffer-create bootstrap-cache--buffer-name)
    (setq bootstrap-cache--resolved-instance-id nil))
  (cl-letf (((symbol-function 'daemonp) (lambda () t)))
    (should (equal "primary" (sprite-resolve-instance-id)))))

(ert-deftest bootstrap/resolve-instance-id-named-daemon ()
  "Returns daemon name when daemonp returns a string."
  (skip-unless (not noninteractive))
  (with-current-buffer (get-buffer-create bootstrap-cache--buffer-name)
    (setq bootstrap-cache--resolved-instance-id nil))
  (cl-letf (((symbol-function 'daemonp) (lambda () "work"))
            ((symbol-function 'setenv) #'ignore))
    (should (equal "work" (sprite-resolve-instance-id)))))

(ert-deftest bootstrap/resolve-instance-id-falls-back-to-solo ()
  "Returns \"solo\" as final fallback when no daemon or known ID."
  (with-current-buffer (get-buffer-create bootstrap-cache--buffer-name)
    (setq bootstrap-cache--resolved-instance-id nil))
  (cl-letf (((symbol-function 'daemonp) (lambda () nil)))
    (let ((sprite-instance-id nil))
      (should (equal "solo" (sprite-resolve-instance-id))))))

(ert-deftest bootstrap/resolve-instance-id-uses-cache ()
  "sprite-instance-name returns sprite-instance-id without recomputing."
  (let ((sprite-instance-id "cached-value"))
    (should (equal "cached-value" (sprite-instance-name)))))

(ert-deftest bootstrap/resolve-instance-id-returns-string ()
  "Return value is always a string."
  (with-current-buffer (get-buffer-create bootstrap-cache--buffer-name)
    (setq bootstrap-cache--resolved-instance-id nil))
  (cl-letf (((symbol-function 'daemonp) (lambda () nil)))
    (let ((sprite-instance-id nil))
      (should (stringp (sprite-resolve-instance-id))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; sprite-state-file-prefix

(ert-deftest bootstrap/config-file-prefix-basic ()
  "Joins host, instance, and name with hyphens."
  (cl-letf (((symbol-function 'sprite-conf-host-and-instance)
             (lambda () (list "myhost" "solo")))
            ((symbol-function 'file-symlink-p) (lambda (_) nil)))
    (let ((user-login-name "user"))
      (should (equal "myhost-solo-eshell"
                     (sprite-state-file-prefix "eshell"))))))

(ert-deftest bootstrap/config-file-prefix-root-includes-login ()
  "Prefix includes login name when running as root."
  (cl-letf (((symbol-function 'sprite-conf-host-and-instance)
             (lambda () (list "myhost" "solo")))
            ((symbol-function 'file-symlink-p) (lambda (_) nil)))
    (let ((user-login-name "root"))
      (should (string-match-p "root" (sprite-state-file-prefix "bookmarks"))))))

(ert-deftest bootstrap/config-file-prefix-returns-string ()
  "Return value is always a string."
  (cl-letf (((symbol-function 'sprite-conf-host-and-instance)
             (lambda () (list "host" "inst")))
            ((symbol-function 'file-symlink-p) (lambda (_) nil)))
    (let ((user-login-name "user"))
      (should (stringp (sprite-state-file-prefix "test"))))))

(ert-deftest bootstrap/config-file-prefix-no-empty-segments ()
  "Prefix does not produce leading, trailing, or consecutive hyphens."
  (cl-letf (((symbol-function 'sprite-conf-host-and-instance)
             (lambda () (list "host" "daemon")))
            ((symbol-function 'file-symlink-p) (lambda (_) nil)))
    (let ((user-login-name "user"))
      (let ((result (sprite-state-file-prefix "bookmarks")))
        (should-not (string-match-p "^-\\|--\\|-$" result))))))

(ert-deftest bootstrap/config-file-prefix-contains-name ()
  "The NAME argument appears in the result."
  (cl-letf (((symbol-function 'sprite-conf-host-and-instance)
             (lambda () (list "host" "inst")))
            ((symbol-function 'file-symlink-p) (lambda (_) nil)))
    (let ((user-login-name "user"))
      (should (string-match-p "recentf" (sprite-state-file-prefix "recentf"))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; sprite-state-path

(ert-deftest bootstrap/conf-state-path-returns-string ()
  "Returns a string path."
  (cl-letf (((symbol-function 'sprite-conf-host-and-instance)
             (lambda () (list "host" "inst")))
            ((symbol-function 'file-symlink-p) (lambda (_) nil)))
    (let ((user-login-name "user"))
      (should (stringp (sprite-state-path "bookmarks"))))))

(ert-deftest bootstrap/conf-state-path-contains-state-dir ()
  "Result path contains the state directory name."
  (cl-letf (((symbol-function 'sprite-conf-host-and-instance)
             (lambda () (list "host" "inst")))
            ((symbol-function 'file-symlink-p) (lambda (_) nil)))
    (let ((user-login-name "user"))
      (should (string-match-p sprite--conf-state-directory
                              (sprite-state-path "bookmarks"))))))

(ert-deftest bootstrap/conf-state-path-rooted-in-emacs-dir ()
  "Result path is under `user-emacs-directory'."
  (cl-letf (((symbol-function 'sprite-conf-host-and-instance)
             (lambda () (list "host" "inst")))
            ((symbol-function 'file-symlink-p) (lambda (_) nil)))
    (let ((user-login-name "user"))
      (should (string-prefix-p (expand-file-name user-emacs-directory)
                               (expand-file-name (sprite-state-path "bookmarks")))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; buffer-derived-mode-p

(ert-deftest bootstrap/buffer-derived-mode-p-exact-match ()
  "Returns t when buffer uses the exact mode."
  (with-temp-buffer
    (text-mode)
    (should (buffer-derived-mode-p (current-buffer) 'text-mode))))

(ert-deftest bootstrap/buffer-derived-mode-p-parent-match ()
  "Returns t when mode is a parent of the buffer's major-mode."
  (with-temp-buffer
    (emacs-lisp-mode)
    (should (buffer-derived-mode-p (current-buffer) 'prog-mode))))

(ert-deftest bootstrap/buffer-derived-mode-p-no-match ()
  "Returns nil when mode does not match."
  (with-temp-buffer
    (text-mode)
    (should-not (buffer-derived-mode-p (current-buffer) 'emacs-lisp-mode))))

(ert-deftest bootstrap/buffer-derived-mode-p-accepts-name-string ()
  "Buffer argument can be a buffer-name string."
  (let ((buf (get-buffer-create " *bootstrap-mode-name-test*")))
    (unwind-protect
        (progn
          (with-current-buffer buf (emacs-lisp-mode))
          (should (buffer-derived-mode-p " *bootstrap-mode-name-test*" 'emacs-lisp-mode)))
      (kill-buffer buf))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; buffer-line-count

(ert-deftest bootstrap/buffer-line-count-single-line ()
  "A buffer with one line of text reports 1."
  (with-temp-buffer
    (insert "hello")
    (should (= 1 (buffer-line-count (current-buffer))))))

(ert-deftest bootstrap/buffer-line-count-multiple-lines ()
  "Reports the correct count for multi-line content."
  (with-temp-buffer
    (insert "line1\nline2\nline3")
    (should (= 3 (buffer-line-count (current-buffer))))))

(ert-deftest bootstrap/buffer-line-count-returns-integer ()
  "Return value is an integer."
  (with-temp-buffer
    (insert "a\nb\nc")
    (should (integerp (buffer-line-count (current-buffer))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; buffer-directory

(ert-deftest bootstrap/buffer-directory-non-buffer-returns-nil ()
  "Returns nil for a non-buffer argument."
  (should-not (buffer-directory "not-a-buffer"))
  (should-not (buffer-directory 42))
  (should-not (buffer-directory nil)))

(ert-deftest bootstrap/buffer-directory-no-file-returns-nil ()
  "Returns nil for a scratch buffer not visiting a file."
  (with-temp-buffer
    (should-not (buffer-directory (current-buffer)))))

(ert-deftest bootstrap/buffer-directory-file-buffer ()
  "Returns the directory portion of a file-visiting buffer's path."
  (let ((tmp (make-temp-file "ert-bootstrap-bufdir-")))
    (unwind-protect
        (let ((buf (find-file-noselect tmp)))
          (unwind-protect
              (should (equal (file-name-directory tmp)
                             (buffer-directory buf)))
            (kill-buffer buf)))
      (delete-file tmp))))

(ert-deftest bootstrap/buffer-directory-returns-string-or-nil ()
  "Return value is always a string or nil."
  (with-temp-buffer
    (let ((result (buffer-directory (current-buffer))))
      (should (or (null result) (stringp result))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; buffers-matching-mode

(ert-deftest bootstrap/buffers-matching-mode-finds-match ()
  "Returns a list including buffers with the given mode."
  (let ((buf (get-buffer-create " *bootstrap-mode-test*")))
    (unwind-protect
        (progn
          (with-current-buffer buf (text-mode))
          (should (member buf (buffers-matching-mode 'text-mode))))
      (kill-buffer buf))))

(ert-deftest bootstrap/buffers-matching-mode-returns-list ()
  "Return value is always a list."
  (should (listp (buffers-matching-mode 'text-mode))))

(ert-deftest bootstrap/buffers-matching-mode-no-false-positives ()
  "Does not include buffers in a different mode."
  (let ((b1 (get-buffer-create " *bootstrap-mode-a*"))
        (b2 (get-buffer-create " *bootstrap-mode-b*")))
    (unwind-protect
        (progn
          (with-current-buffer b1 (emacs-lisp-mode))
          (with-current-buffer b2 (text-mode))
          (let ((results (buffers-matching-mode 'emacs-lisp-mode)))
            (should (member b1 results))
            (should-not (member b2 results))))
      (kill-buffer b1)
      (kill-buffer b2))))

(ert-deftest bootstrap/buffers-matching-mode-empty-for-unknown ()
  "Returns empty list when no buffers use a synthetic unknown mode."
  (should (null (buffers-matching-mode 'bootstrap-ert-fake-mode-xyz))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; buffers-matching-path

(ert-deftest bootstrap/buffers-matching-path-finds-match ()
  "Finds buffers whose file name matches the regexp."
  (let ((tmp (make-temp-file "ert-bootstrap-path-")))
    (unwind-protect
        (let ((buf (find-file-noselect tmp)))
          (unwind-protect
              (should (member buf (buffers-matching-path (regexp-quote tmp))))
            (kill-buffer buf)))
      (delete-file tmp))))

(ert-deftest bootstrap/buffers-matching-path-no-match ()
  "Returns nil when no buffer path matches."
  (should (null (buffers-matching-path "/__no_such_ert_path_xyz__/"))))

(ert-deftest bootstrap/buffers-matching-path-returns-list ()
  "Return value is always a list."
  (should (listp (buffers-matching-path ".*"))))

(ert-deftest bootstrap/buffers-matching-path-excludes-scratch ()
  "Scratch buffers (no file name) are not included."
  (with-temp-buffer
    (should-not (member (current-buffer) (buffers-matching-path ".*")))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; clean-kill-ring-filter-catch-p

(ert-deftest bootstrap/clean-kill-ring-filter-catches-empty ()
  "Empty string is caught."
  (should (clean-kill-ring-filter-catch-p "")))

(ert-deftest bootstrap/clean-kill-ring-filter-catches-whitespace ()
  "Whitespace-only string is caught."
  (should (clean-kill-ring-filter-catch-p "   ")))

(ert-deftest bootstrap/clean-kill-ring-filter-catches-newlines ()
  "Newline-only string is caught."
  (should (clean-kill-ring-filter-catch-p "\n\n")))

(ert-deftest bootstrap/clean-kill-ring-filter-passes-content ()
  "Non-blank string is not caught."
  (should-not (clean-kill-ring-filter-catch-p "hello world")))

(ert-deftest bootstrap/clean-kill-ring-filter-passes-padded-content ()
  "String with surrounding whitespace but real content is not caught."
  (should-not (clean-kill-ring-filter-catch-p "  hello  ")))

(ert-deftest bootstrap/clean-kill-ring-filter-custom-filter ()
  "Custom filters in `clean-kill-ring-filters' are applied."
  (let ((clean-kill-ring-filters (list (lambda (s) (string-prefix-p "BAD:" s)))))
    (should (clean-kill-ring-filter-catch-p "BAD:payload"))
    (should-not (clean-kill-ring-filter-catch-p "GOOD:payload"))))

(ert-deftest bootstrap/clean-kill-ring-filter-returns-t-or-nil ()
  "Return value is exactly t or nil, not just truthy/falsy."
  (should (eq t (clean-kill-ring-filter-catch-p "")))
  (should (eq nil (clean-kill-ring-filter-catch-p "text"))))

(ert-deftest bootstrap/clean-kill-ring-filter-strips-properties ()
  "Text properties on the string do not affect matching."
  (let ((s (copy-sequence "hello")))
    (put-text-property 0 5 'face 'bold s)
    (should-not (clean-kill-ring-filter-catch-p s))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; clean-kill-ring-clean

(ert-deftest bootstrap/clean-kill-ring-removes-blanks ()
  "Blank strings are removed from `kill-ring'."
  (let ((kill-ring (list "hello" "" "world" "  "))
        (clean-kill-ring-prevent-duplicates nil))
    (clean-kill-ring-clean nil)
    (should (equal '("hello" "world") kill-ring))))

(ert-deftest bootstrap/clean-kill-ring-empty-input ()
  "Works on an empty `kill-ring' without error."
  (let ((kill-ring nil))
    (clean-kill-ring-clean)
    (should (null kill-ring))))

(ert-deftest bootstrap/clean-kill-ring-all-blank ()
  "When all entries are blank, `kill-ring' becomes nil."
  (let ((kill-ring (list "" "  " "\n"))
        (clean-kill-ring-prevent-duplicates nil))
    (clean-kill-ring-clean nil)
    (should (null kill-ring))))

(ert-deftest bootstrap/clean-kill-ring-dedup-with-arg ()
  "Duplicate entries are removed when REMOVE-DUPS is non-nil."
  (let ((kill-ring (list "a" "b" "a" "b" "c")))
    (clean-kill-ring-clean t)
    (should (= (length kill-ring)
               (length (delete-dups (copy-sequence kill-ring)))))))

(ert-deftest bootstrap/clean-kill-ring-dedup-from-variable ()
  "Deduplication occurs when `clean-kill-ring-prevent-duplicates' is t."
  (let ((kill-ring (list "x" "y" "x"))
        (clean-kill-ring-prevent-duplicates t))
    (clean-kill-ring-clean)
    (should (= 2 (length kill-ring)))))

(ert-deftest bootstrap/clean-kill-ring-no-dedup-when-disabled ()
  "Duplicates are kept when both dedup flags are nil."
  (let ((kill-ring (list "x" "y" "x"))
        (clean-kill-ring-prevent-duplicates nil))
    (clean-kill-ring-clean nil)
    (should (= 3 (length kill-ring)))))

(ert-deftest bootstrap/clean-kill-ring-preserves-order ()
  "Relative order of surviving entries is preserved."
  (let ((kill-ring (list "first" "second" "third"))
        (clean-kill-ring-prevent-duplicates nil))
    (clean-kill-ring-clean nil)
    (should (equal '("first" "second" "third") kill-ring))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; uniquify-region-lines

(ert-deftest bootstrap/uniquify-region-collapses-adjacent-dups ()
  "Two adjacent identical lines are collapsed to one."
  (with-temp-buffer
    (insert "alpha\nalpha\nbeta\n")
    (uniquify-region-lines (point-min) (point-max))
    (should (equal "alpha\nbeta\n" (buffer-string)))))

(ert-deftest bootstrap/uniquify-region-collapses-many-dups ()
  "Three or more identical adjacent lines collapse to one."
  (with-temp-buffer
    (insert "dup\ndup\ndup\n")
    (uniquify-region-lines (point-min) (point-max))
    (should (equal "dup\n" (buffer-string)))))

(ert-deftest bootstrap/uniquify-region-keeps-non-adjacent-dups ()
  "Non-adjacent duplicates are preserved."
  (with-temp-buffer
    (insert "a\nb\na\n")
    (uniquify-region-lines (point-min) (point-max))
    (should (equal "a\nb\na\n" (buffer-string)))))

(ert-deftest bootstrap/uniquify-region-no-change-when-unique ()
  "Buffer content is unchanged when all lines are unique."
  (with-temp-buffer
    (insert "a\nb\nc\n")
    (uniquify-region-lines (point-min) (point-max))
    (should (equal "a\nb\nc\n" (buffer-string)))))

(ert-deftest bootstrap/uniquify-region-empty-buffer-no-error ()
  "Works on an empty buffer without signaling an error."
  (with-temp-buffer
    (should-not (uniquify-region-lines (point-min) (point-max)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; uniquify-buffer-lines

(ert-deftest bootstrap/uniquify-buffer-deduplicates ()
  "Removes adjacent duplicate lines from the whole buffer."
  (with-temp-buffer
    (insert "x\nx\ny\n")
    (uniquify-buffer-lines)
    (should (equal "x\ny\n" (buffer-string)))))

(ert-deftest bootstrap/uniquify-buffer-no-change-when-unique ()
  "No-op when all lines are already unique."
  (with-temp-buffer
    (insert "a\nb\nc\n")
    (uniquify-buffer-lines)
    (should (equal "a\nb\nc\n" (buffer-string)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; overmark-font-lock-width-keyword

(ert-deftest bootstrap/overmark-font-lock-width-keyword-returns-list ()
  "Returns a non-nil list."
  (should (listp (overmark-font-lock-width-keyword 80)))
  (should (overmark-font-lock-width-keyword 80)))

(ert-deftest bootstrap/overmark-font-lock-width-keyword-regexp-matches-long ()
  "The keyword regexp matches a line longer than the specified width."
  (let* ((kw (overmark-font-lock-width-keyword 80))
         (re (caar kw))
         (long-line (make-string 85 ?a)))
    (should (string-match re long-line))))

(ert-deftest bootstrap/overmark-font-lock-width-keyword-regexp-no-match-short ()
  "The keyword regexp does not match a line at or under the width."
  (let* ((kw (overmark-font-lock-width-keyword 80))
         (re (caar kw))
         (short-line (make-string 79 ?a)))
    (should-not (string-match re short-line))))

(ert-deftest bootstrap/overmark-font-lock-width-keyword-uses-warning-face ()
  "The keyword specifies `font-lock-warning-face'."
  (let ((result (overmark-font-lock-width-keyword 80)))
    (should (eq 'font-lock-warning-face (nth 1 (cadar result))))))

(ert-deftest bootstrap/overmark-font-lock-width-keyword-respects-width ()
  "Different widths produce different regexps."
  (let ((kw-60 (caar (overmark-font-lock-width-keyword 60)))
        (kw-120 (caar (overmark-font-lock-width-keyword 120))))
    (should-not (equal kw-60 kw-120))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; overmark-font-lock-show-tabs

(ert-deftest bootstrap/overmark-font-lock-show-tabs-returns-list ()
  "Returns a non-nil list."
  (should (listp (overmark-font-lock-show-tabs)))
  (should (overmark-font-lock-show-tabs)))

(ert-deftest bootstrap/overmark-font-lock-show-tabs-matches-tab ()
  "The pattern in the result matches a literal tab character."
  (let* ((result (overmark-font-lock-show-tabs))
         (pattern (caar result)))
    (should (string-match pattern "\t"))))

(ert-deftest bootstrap/overmark-font-lock-show-tabs-no-match-space ()
  "The tab pattern does not match a space."
  (let* ((result (overmark-font-lock-show-tabs))
         (pattern (caar result)))
    (should-not (string-match pattern " "))))

(ert-deftest bootstrap/overmark-font-lock-show-tabs-pure ()
  "Returns an equal value on every call (no side effects)."
  (should (equal (overmark-font-lock-show-tabs) (overmark-font-lock-show-tabs))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; set-tab-width

(ert-deftest bootstrap/set-tab-width-sets-locally ()
  "Sets `tab-width' buffer-locally."
  (with-temp-buffer
    (set-tab-width 4)
    (should (= 4 tab-width))
    (should (local-variable-p 'tab-width))))

(ert-deftest bootstrap/set-tab-width-various-values ()
  "Accepts different numeric values."
  (with-temp-buffer (set-tab-width 2) (should (= 2 tab-width)))
  (with-temp-buffer (set-tab-width 8) (should (= 8 tab-width))))

(ert-deftest bootstrap/set-tab-width-does-not-affect-other-buffers ()
  "Does not change `tab-width' in other buffers."
  (let ((other (get-buffer-create " *bootstrap-tab-test*")))
    (unwind-protect
        (with-current-buffer other
          (let ((before (if (local-variable-p 'tab-width)
                            tab-width
                          (default-value 'tab-width))))
            (with-temp-buffer (set-tab-width 2))
            (should (equal before (if (local-variable-p 'tab-width)
                                      tab-width
                                    (default-value 'tab-width))))))
      (kill-buffer other))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; toggle-word-wrap

(ert-deftest bootstrap/toggle-word-wrap-rejects-non-nil-arg ()
  "Signals `user-error' when called with a non-nil argument."
  (should-error (toggle-word-wrap 'something) :type 'user-error)
  (should-error (toggle-word-wrap t) :type 'user-error)
  (should-error (toggle-word-wrap 1) :type 'user-error))

(ert-deftest bootstrap/toggle-word-wrap-nil-ok ()
  "Calling with nil does not signal an error."
  (with-temp-buffer
    (cl-letf (((symbol-function 'turn-on-soft-wrap) #'ignore)
              ((symbol-function 'turn-on-hard-wrap) #'ignore))
      (should-not (toggle-word-wrap nil)))))

(ert-deftest bootstrap/toggle-word-wrap-no-arg-ok ()
  "Calling with no argument does not signal an error."
  (with-temp-buffer
    (cl-letf (((symbol-function 'turn-on-soft-wrap) #'ignore)
              ((symbol-function 'turn-on-hard-wrap) #'ignore))
      (should-not (toggle-word-wrap)))))

(ert-deftest bootstrap/toggle-word-wrap-delegates-correctly ()
  "Calls turn-on-soft-wrap when hard-wrapping, turn-on-hard-wrap when not."
  (with-temp-buffer
    (let ((calls nil))
      (cl-letf (((symbol-function 'turn-on-soft-wrap)
                 (lambda () (push 'soft calls)))
                ((symbol-function 'turn-on-hard-wrap)
                 (lambda () (push 'hard calls))))
        ;; With auto-fill-function set, should go to soft-wrap
        (setq-local auto-fill-function #'ignore)
        (toggle-word-wrap)
        (should (equal '(soft) calls))
        ;; With no auto-fill-function, should go to hard-wrap
        (setq calls nil)
        (setq-local auto-fill-function nil)
        (toggle-word-wrap)
        (should (equal '(hard) calls))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; unfill-region

(ert-deftest bootstrap/unfill-region-joins-plain-lines ()
  "Joins soft-wrapped lines that start with a normal character."
  (with-temp-buffer
    (insert "This is a long\nsentence here.\n")
    (unfill-region (point-min) (point-max))
    (should (equal "This is a long sentence here.\n" (buffer-string)))))

(ert-deftest bootstrap/unfill-region-preserves-blank-lines ()
  "Blank lines (paragraph separators) are not joined."
  (with-temp-buffer
    (insert "paragraph one\n\nparagraph two\n")
    (unfill-region (point-min) (point-max))
    (should (string-match-p "\n\n" (buffer-string)))))

(ert-deftest bootstrap/unfill-region-preserves-indented-lines ()
  "Lines starting with whitespace (code/quote) are not joined."
  (with-temp-buffer
    (insert "normal text\n  indented line\n")
    (unfill-region (point-min) (point-max))
    (should (string-match-p "\n  indented" (buffer-string)))))

(ert-deftest bootstrap/unfill-region-preserves-list-items ()
  "Lines starting with * are not joined."
  (with-temp-buffer
    (insert "some text\n* list item\n")
    (unfill-region (point-min) (point-max))
    (should (string-match-p "\n\\* list item" (buffer-string)))))

(ert-deftest bootstrap/unfill-region-empty-no-error ()
  "Works on an empty buffer without error."
  (with-temp-buffer
    (should-not (unfill-region (point-min) (point-max)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; ensure-frame-font

(ert-deftest bootstrap/ensure-font-sets-when-absent ()
  "Sets font when no font entry exists in `default-frame-alist'."
  (let ((default-frame-alist nil))
    (cl-letf (((symbol-function 'set-frame-font) #'ignore))
      (ensure-frame-font "Mono" 12)
      (should (assoc 'font default-frame-alist)))))

(ert-deftest bootstrap/ensure-font-noop-when-present ()
  "Does nothing when a font entry already exists."
  (let ((default-frame-alist (list (cons 'font "Existing-10"))))
    (cl-letf (((symbol-function 'set-frame-font) #'ignore))
      (ensure-frame-font "Other" 14)
      (should (equal "Existing-10" (cdr (assoc 'font default-frame-alist)))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; disable-all-themes / cmdr-theme-mode

(ert-deftest bootstrap/default-theme-enables-modus-operandi ()
  "Configure theme options via `cmdr-theme' before selecting modus-operandi."
  (require 'modus-themes)
  (require 'cmdr-theme)
  (let ((modus-themes-deuteranopia nil)
        (modus-themes-common-palette-overrides nil)
        selected)
    (cl-letf (((symbol-function 'modus-themes-select)
               (lambda (theme)
                 (should modus-themes-deuteranopia)
                 (should
                  (equal modus-themes-common-palette-overrides
                         '((border-mode-line-active bg-mode-line-active)
                           (border-mode-line-inactive bg-mode-line-inactive)
                           (message-separator bg-main))))
                 (push theme selected))))
      (cmdr-theme-apply-default-theme)
      (should (equal '(modus-operandi) selected)))))

(ert-deftest bootstrap/gptel-cache-defaults ()
  "Default `gptel-cache' enables caching for system prompts and tools."
  (should (equal (default-value 'gptel-cache) '(system tool)))
  (require 'gptel-request)
  (should (equal (default-value 'gptel-cache) '(system tool))))

(ert-deftest bootstrap/disable-all-themes-calls-disable-for-each ()
  "Calls `disable-theme' for every entry in `custom-enabled-themes'."
  (let ((custom-enabled-themes '(theme-a theme-b theme-c))
        (disabled nil))
    (cl-letf (((symbol-function 'disable-theme)
               (lambda (theme) (push theme disabled))))
      (disable-all-themes)
      (should (equal (sort disabled #'string<)
                     (sort '(theme-a theme-b theme-c) #'string<))))))

(ert-deftest bootstrap/disable-all-themes-empty-list-no-error ()
  "Works without error when no themes are enabled."
  (let ((custom-enabled-themes nil))
    (cl-letf (((symbol-function 'disable-theme) #'ignore))
      (should-not (disable-all-themes)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; sprite state startup

(ert-deftest bootstrap/one-startup-batch-includes-appearance ()
  "Run appearance and core operations in one startup batch."
  (let ((ops (bootstrap-test/startup-functions)))
    (should (memq 'cmdr-theme-mode ops))
    (should (memq #'sprite-startup-mark-complete emacs-startup-hook))
    (should-not (memq #'sprite-state-set-up-custom-file after-init-hook))
    (should (equal custom-file (sprite-state-path "custom.el")))
    (should (memq #'cmdr-frame-apply-silent-startup after-init-hook))
    (should-not (fboundp 'bootstrap-setup-custom-file))
    (should cmdr-frame-silent-startup)
    (should (memq 'hud-modeline-mode ops))
    (should (eq 'cmdr-agent-shell-setup
                (alist-get 'agent-shell-mode-hook
                           (cmdr-spec-hooks (cmdr-spec-get 'agent-shell)))))
    (should-not (memq 'agent-shell-quota-mode-line-mode ops))
    (should (= agent-shell-quota-refresh-interval 300))
    (should (equal gptel-cache '(system tool)))
    (should (memq #'sprite-startup-run emacs-startup-hook))
    (should-not (memq #'sprite-startup-run window-setup-hook))
    (should-not (memq 'bootstrap-after-first-frame window-setup-hook))))

(ert-deftest bootstrap/startup-lifecycle-is-owned-by-sprite ()
  "Startup batch, GC suspension and timing live in sprite, not bootstrap."
  (seq-do (lambda (fn) (should-not (fboundp fn)))
          '(bootstrap-run-startup bootstrap-report-startup-timing
            bootstrap--restore-startup-gc bootstrap-startup-mark-complete
            bootstrap-quickstart-is-stale-p bootstrap-package-quickstart))
  (should-not (boundp 'bootstrap--quickstart-rebuild-needed)))

(ert-deftest bootstrap/programming-startup-configures-state-first ()
  "Project consumers see instance paths before Eglox starts."
  (should-not (memq 'sprite-state-configure (bootstrap-test/startup-functions)))
  (should (memq 'eglox-global-mode (bootstrap-test/startup-functions)))
  (should (< (seq-position (bootstrap-test/startup-functions) 'sprite-state-global-mode)
             (seq-position (bootstrap-test/startup-functions) 'eglox-global-mode))))

(ert-deftest bootstrap/sprite-state-startup-order ()
  "State mode starts after configuration and defers desktop restoration."
  (should (memq 'sprite-state-global-mode (bootstrap-test/startup-functions)))
  (should (memq 'sprite-state-start-desktop (bootstrap-test/startup-functions)))
  (should (< (seq-position (bootstrap-test/startup-functions) 'sprite-state-global-mode)
             (seq-position (bootstrap-test/startup-functions) 'sprite-state-start-desktop)))
  (should sprite-state-recentf-enabled)
  (should (= sprite-desktop-eager-count 1))
  (should sprite-state-desktop-deferred))

(ert-deftest bootstrap/orgx-uses-lightweight-global-mode ()
  "Enable Orgx through its own lazy global entry point."
  (should (member '(:mode orgx-global-mode) sprite-startup-operations))
  (should-not (assq 'org-load-hook sprite-state-mode-hooks)))

(ert-deftest bootstrap/cmdr-discovery-runs-as-startup-op-when-advised ()
  "Run advised, no-argument Cmdr discovery through its startup `:op' entry."
  (require 'sprite-batch)
  (should (member '(:op cmdr-spec-discover) sprite-startup-operations))
  (let ((calls 0))
    (cl-letf (((symbol-function 'cmdr-spec-discover)
               (lambda () (cl-incf calls))))
      (unwind-protect
          (progn
            (advice-add 'cmdr-spec-discover :after #'ignore)
            (sprite-batch--execute-operation '(:op cmdr-spec-discover) '(1))
            (should (= calls 1)))
        (advice-remove 'cmdr-spec-discover #'ignore)))))

(ert-deftest bootstrap/cmdr-hooks-owned-by-sprite-state ()
  "Install activation hooks before discovery and remove them on disable."
  (require 'sprite-state)
  (let ((sprite-state-global-mode nil)
        (sprite-state--active nil)
        (sprite-state--owned-hooks nil)
        (sprite-state--desktop-timer nil)
        (sprite-state-desktop-deferred t)
        (cmdr-spec-agent-shell-activate-hook nil)
        (cmdr-spec-gptel-activate-hook nil)
        (sprite-state-mode-hooks
         '((cmdr-spec-agent-shell-activate-hook . agent-shell-queue-global-mode)
           (cmdr-spec-gptel-activate-hook . setup-core-gptel-activate)))
        (agent-count 0)
        (gptel-count 0))
    (cl-letf (((symbol-function 'sprite-state-configure) #'ignore)
              ((symbol-function 'sprite-state--apply-settings) #'ignore)
              ((symbol-function 'sprite-state--restore-settings) #'ignore)
              ((symbol-function 'sprite-state-modes-initialize) #'ignore)
              ((symbol-function 'sprite-state--start-mode) #'ignore)
              ((symbol-function 'sprite-state--stop-owned-modes) #'ignore)
              ((symbol-function 'agent-shell-queue-global-mode)
               (lambda () (cl-incf agent-count)))
              ((symbol-function 'setup-core-gptel-activate)
               (lambda () (cl-incf gptel-count))))
      (unwind-protect
          (progn
            (sprite-state-global-mode 1)
            (run-hooks 'cmdr-spec-agent-shell-activate-hook)
            (run-hooks 'cmdr-spec-gptel-activate-hook)
            (should (= agent-count 1))
            (should (= gptel-count 1))
            (sprite-state-global-mode -1)
            (should-not cmdr-spec-agent-shell-activate-hook)
            (should-not cmdr-spec-gptel-activate-hook)
            (sprite-state-global-mode 1)
            (should (memq #'agent-shell-queue-global-mode
                          cmdr-spec-agent-shell-activate-hook))
            (should (memq #'setup-core-gptel-activate
                          cmdr-spec-gptel-activate-hook)))
        (when sprite-state-global-mode (sprite-state-global-mode -1))))))

(ert-deftest bootstrap/completing-read-history-hooks-into-state-mode ()
  "Run history setup from the hook `sprite-state-global-mode' actually runs."
  (should (memq 'annotated-completing-read-setup-history
                (ensure-list
                 (alist-get (intern (format "%s-hook" 'sprite-state-global-mode))
                            (cmdr-spec-hooks (cmdr-spec-get 'sprite))))))
  (should-not (assq 'sprite-state-mode-global-mode-hook sprite-state-mode-hooks)))

(ert-deftest bootstrap/savehist-dashux-dependency-is-installed ()
  "Resolve the startup history dependency without a development checkout."
  (let ((load-path (seq-remove
                    (lambda (directory)
                      (and (stringp directory)
                           (string-match-p "/src/dashux/?\\'" directory)))
                    load-path)))
    (should (locate-library "dashux")))
  (should (eq (alist-get 'savehist-mode-hook (cmdr-spec-hooks (cmdr-spec-get 'dashux)))
              'dashux-setup-savehist))
  (should (fboundp 'dashux-setup-savehist)))

(ert-deftest bootstrap/startup-priorities-and-dependencies ()
  "Initialize early interaction and register dependencies before consumers."
  (let ((ops (bootstrap-test/startup-functions)))
    (seq-do (lambda (pair)
              (let ((before (seq-position ops (car pair)))
                    (after (seq-position ops (cdr pair))))
                (should before)
                (should after)
                (should (< before after))))
            '((sprite-state-global-mode . cmdr-frame-mode)
              (sprite-state-global-mode . cmdr-spec-discover)
              (cmdr-spec-discover . minaid-mode)
              (minaid-mode . sprite-state-start-desktop)
              (cmdr-mode . sprite-mode)
              (sprite-state-start-desktop . sprite-mode)
              (chex-global-mode . sprite-state-start-desktop)
              (eglox-global-mode . sprite-state-start-desktop)))
    (should-not (memq 'nerd-icons-completion-mode ops))
    (should-not (memq 'arch-elpa-refresh-package-quickstart-async ops))
    (should-not (memq 'bootstrap-register-packages ops))
    (should-not (memq 'mcpkit-init-services ops))
    (should-not (memq 'mcpkit-agent-shell-mode ops))
    (should-not (memq 'mcpkit-gptel-mode ops))
    (should-not (memq 'builder-mode ops))
    (should-not (memq 'grepx-mode ops))
    (should-not (memq 'magit-dash-global-mode ops))
    (should-not (memq 'mailx-global-mode ops))
    (should-not (memq 'denote-dash-global-mode ops))
    (should-not (memq 'telegax-global-mode ops))
    (let ((entry (seq-find (lambda (e)
                             (and (consp e)
                                  (eq (car-safe (plist-get e :form)) 'sprite-run-batch)))
                           sprite-startup-operations))
          (noninteractive nil)
          captured-ops)
      (should entry)
      (cl-letf (((symbol-function 'sprite-run-batch)
                 (lambda (&rest args)
                   (setq captured-ops (plist-get args :operations)))))
        (sprite-batch--execute-operation entry '(1)))
      (let ((maintenance-ops (seq-map (lambda (item)
                                        (if (and (consp item) (plist-member item :op))
                                            (plist-get item :op)
                                          item))
                                      captured-ops)))
        (should (seq-every-p (lambda (item) (and (consp item) (plist-member item :op)))
                             captured-ops))
        (should (< (seq-position maintenance-ops 'arch-elpa-register-groups)
                   (seq-position maintenance-ops 'arch-elpa-install-packages)))
        (should (memq 'arch-elpa-refresh-package-quickstart-async maintenance-ops))))))

(ert-deftest bootstrap/deferred-builder-and-agent-shell-integrations ()
  "Defer task and queue loading until their respective features are used."
  (let ((ops (bootstrap-test/startup-functions)))
    (should-not (memq 'bootstrap-require-builder-tasks ops))
    (should-not (memq 'agent-shell-queue-global-mode ops)))
  (should (equal (cmdr-spec-activate-hook (cmdr-spec-get 'agent-shell))
                 '(cmdr-agent-shell-queue-setup cmdr-agent-shell-mcpkit-setup)))
  (should (memq 'cmdr-mail-setup (cmdr-spec-activate-hook (cmdr-spec-get 'mail))))
  (should-not (alist-get 'cmdr-spec-mailx-activate-hook sprite-state-mode-hooks)))

(ert-deftest bootstrap/treesit-auto-loads-before-configuration ()
  "YAML treesit-auto preference is managed by eglox, not bootstrap."
  (require 'eglox-global)
  (should-not (fboundp 'bootstrap-treesit-auto))
  (should eglox-prefer-legacy-yaml-mode))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(ert-deftest bootstrap/overmark-enabled-from-editing-hooks ()
  "Enable the global mode lazily from the first prog or text buffer."
  (seq-do (lambda (hook)
            (should (eq (alist-get hook (cmdr-spec-hooks (cmdr-spec-get 'overmark)))
                        'overmark-global-mode)))
          '(prog-mode-hook text-mode-hook))
  (should-not (memq 'overmark-global-mode (bootstrap-test/startup-functions))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; kill-buffers-visiting-missing-files

(ert-deftest bootstrap/kill-missing-file-buffers-finds-missing ()
  "Kills and returns path for a buffer whose file no longer exists."
  (let ((tmp (make-temp-file "ert-kill-missing-")))
    (unwind-protect
        (let ((buf (find-file-noselect tmp)))
          (unwind-protect
              (progn
                (delete-file tmp)
                (cl-letf (((symbol-function 'kill-buffer-ask)
                           (lambda (b) (kill-buffer b) t)))
                  (should (member tmp (kill-buffers-visiting-missing-files)))))
            (when (buffer-live-p buf) (kill-buffer buf))))
      (when (file-exists-p tmp) (delete-file tmp)))))

(ert-deftest bootstrap/kill-missing-file-buffers-skips-existing ()
  "Does not include buffers whose file still exists."
  (let ((tmp (make-temp-file "ert-kill-existing-")))
    (unwind-protect
        (let ((buf (find-file-noselect tmp)))
          (unwind-protect
              (cl-letf (((symbol-function 'kill-buffer-ask)
                         (lambda (_) (error "should not be called"))))
                (should-not (member tmp (kill-buffers-visiting-missing-files))))
            (kill-buffer buf)))
      (delete-file tmp))))

(ert-deftest bootstrap/kill-missing-file-buffers-skips-scratch ()
  "Does not prompt for scratch buffers that have no file name."
  (with-temp-buffer
    (cl-letf (((symbol-function 'kill-buffer-ask)
               (lambda (_) (error "should not be called"))))
      (kill-buffers-visiting-missing-files))))

(ert-deftest bootstrap/kill-missing-file-buffers-respects-no ()
  "Excludes buffers from the return value when kill-buffer-ask returns nil."
  (let ((tmp (make-temp-file "ert-kill-no-")))
    (unwind-protect
        (let ((buf (find-file-noselect tmp)))
          (unwind-protect
              (progn
                (delete-file tmp)
                (cl-letf (((symbol-function 'kill-buffer-ask) (lambda (_) nil)))
                  (should-not (kill-buffers-visiting-missing-files))))
            (when (buffer-live-p buf) (kill-buffer buf))))
      (when (file-exists-p tmp) (delete-file tmp)))))

(ert-deftest bootstrap/kill-missing-file-buffers-empty ()
  "Returns nil when there are no missing-file buffers."
  (cl-letf (((symbol-function 'buffer-list) (lambda (&optional _frame) nil)))
    (should-not (kill-buffers-visiting-missing-files))))

(ert-deftest bootstrap/kill-missing-file-buffers-returns-list ()
  "Return value is always a list."
  (cl-letf (((symbol-function 'buffer-list) (lambda (&optional _frame) nil)))
    (should (listp (kill-buffers-visiting-missing-files)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; delight mode lighters

(defmacro bootstrap-test/with-delight-applied (&rest body)
  "Run BODY after ensuring delight lighters are applied, restoring previous mode state."
  (declare (indent 0))
  `(let ((was-on (bound-and-true-p hud-modeline-mode)))
     (unwind-protect
         (progn
           (require 'hud-modeline)
           (unless was-on (hud-modeline-mode 1))
           ,@body)
       (unless was-on
         (when (bound-and-true-p hud-modeline-mode)
           (hud-modeline-mode -1))))))

(ert-deftest bootstrap/delight-fundamental-mode-name ()
  "fundamental-mode sets mode-name lighter to \"fun\" after delight runs.
delight stores (INHIBIT-VAR ORIGINAL LIGHTER) in mode-name; the C mode-line
renderer shows LIGHTER when INHIBIT-VAR is nil."
  (bootstrap-test/with-delight-applied
    (with-temp-buffer
      (fundamental-mode)
      (should (listp mode-name))
      (should (equal "fun" (nth 2 mode-name))))))

(ert-deftest bootstrap/delight-sh-mode-name ()
  "sh-mode sets mode-name lighter to \"sh\" after delight runs."
  (bootstrap-test/with-delight-applied
    (with-temp-buffer
      (sh-mode)
      (should (listp mode-name))
      (should (equal "sh" (nth 2 mode-name))))))

(ert-deftest bootstrap/delight-org-mode-name ()
  "org-mode sets mode-name lighter to \"org\" after delight runs."
  (bootstrap-test/with-delight-applied
    (with-temp-buffer
      (org-mode)
      (should (listp mode-name))
      (should (equal "org" (nth 2 mode-name))))))

(ert-deftest bootstrap/delight-visual-line-mode-lighter ()
  "visual-line-mode lighter in minor-mode-alist is \" wr\" after delight runs."
  (bootstrap-test/with-delight-applied
    (should (equal " wr"
                   (cadr (assq 'visual-line-mode minor-mode-alist))))))

(ert-deftest bootstrap/delight-auto-revert-mode-hidden ()
  "auto-revert-mode lighter in minor-mode-alist is nil once the mode first runs.
hud-modeline applies pending lighters from the mode's own hook rather than
on file load."
  (bootstrap-test/with-delight-applied
    (require 'autorevert)
    (with-temp-buffer
      (auto-revert-mode 1)
      (auto-revert-mode -1))
    (should (null (cadr (assq 'auto-revert-mode minor-mode-alist))))))

(ert-deftest bootstrap/delight-eldoc-mode-hidden ()
  "eldoc-mode lighter in minor-mode-alist is nil after delight runs."
  (bootstrap-test/with-delight-applied
    (require 'eldoc)
    (should (null (cadr (assq 'eldoc-mode minor-mode-alist))))))

(ert-deftest bootstrap/with-temporary-package-require-calls-install-when-missing ()
  "Test that `with-temporary-package-require' installs the package if not present."
  (let (installed-called require-called)
    (cl-letf (((symbol-function 'package-installed-p) (lambda (_pkg) nil))
              ((symbol-function 'package-install) (lambda (pkg) (setq installed-called pkg)))
              ((symbol-function 'package-initialize) #'ignore)
              ((symbol-function 'require) (lambda (feature &rest _) (setq require-called feature))))
      (with-temporary-package-require 'package-lint
        :path "/tmp/fake-lint-path"
        (should (eq 'package-lint installed-called))
        (should (eq 'package-lint require-called))))))

(ert-deftest bootstrap/with-temporary-package-require-skips-install-when-present ()
  "Test that `with-temporary-package-require' skips installation if already present."
  (let (installed-called require-called)
    (cl-letf (((symbol-function 'package-installed-p) (lambda (_pkg) t))
              ((symbol-function 'package-install) (lambda (pkg) (setq installed-called pkg)))
              ((symbol-function 'package-initialize) #'ignore)
              ((symbol-function 'require) (lambda (feature &rest _) (setq require-called feature))))
      (with-temporary-package-require 'package-lint
        :path "/tmp/fake-lint-path2"
        (should-not installed-called)
        (should (eq 'package-lint require-called))))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; cmdr-transient-insert-suffix-once

(ert-deftest bootstrap/transient-insert-suffix-once-idempotent ()
  "cmdr-transient-insert-suffix-once inserts only once and handles missing layouts."
  (require 'transient)
  ;; 1. No-op without error when prefix has no layout
  (should (null (cmdr-transient-insert-suffix-once
                 'bootstrap--test-nonexistent-menu
                 '(-1 0)
                 '("x" "test command" ignore))))
  ;; 2. Inserts suffix into a defined prefix
  (transient-define-prefix bootstrap--test-ert-menu ()
    ["Test"
     ("a" "Action A" ignore)])
  (should (cmdr-transient-insert-suffix-once
           'bootstrap--test-ert-menu
           '(-1 0)
           '("x" "test command" ignore)))
  (should (ignore-errors (transient-get-suffix 'bootstrap--test-ert-menu "x")))
  ;; 3. Second call is idempotent (no-ops and does not duplicate or error)
  (should (null (cmdr-transient-insert-suffix-once
                 'bootstrap--test-ert-menu
                 '(-1 0)
                 '("x" "test command" ignore))))
  (should (ignore-errors (transient-get-suffix 'bootstrap--test-ert-menu "x"))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; sprite-run-startup-operations (generator iterator)

(ert-deftest bootstrap/cmdr-starts-before-sprite-mode ()
  "Initialize the parent keymap before Sprite installs its prefix."
  (should (memq 'cmdr-mode (bootstrap-test/startup-functions)))
  (should (memq 'sprite-mode (bootstrap-test/startup-functions)))
  (should (< (seq-position (bootstrap-test/startup-functions) 'cmdr-mode)
             (seq-position (bootstrap-test/startup-functions) 'sprite-mode))))

(ert-deftest bootstrap/chex-mode-available-to-startup-hook ()
  "The late startup hook can invoke Chex before it has been loaded."
  (should (memq 'chex-global-mode (bootstrap-test/startup-functions)))
  (should (fboundp 'chex-global-mode)))

(ert-deftest bootstrap/run-enable-modes-hook-noninteractive ()
  "Executes all hook functions in order and calls on-done when noninteractive."
  (let* ((order nil)
         (done nil)
         (noninteractive t)
         (test-hook (list (lambda (arg) (push (cons 'f1 arg) order))
                          (lambda () (push 'f2 order))
                          (lambda (arg) (push (cons 'f3 arg) order)))))
    (sprite-run-startup-operations test-hook :on-done (lambda () (setq done t)))
    (should (equal '((f1 . 1) f2 (f3 . 1)) (nreverse order)))
    (should (eq t done))))

(ert-deftest bootstrap/startup-operation-uses-actual-arity ()
  "Enable optional-argument modes and call zero-argument operations without arguments."
  (let ((calls nil))
    (cl-letf (((symbol-function 'help-function-arglist)
               (lambda (&rest _) '(&rest args))))
      (sprite--execute-startup-operation (lambda () (push 'zero calls)))
      (sprite--execute-startup-operation (lambda (&optional arg) (push arg calls)))
      (should (equal (reverse calls) '(zero 1))))))

(defvar bootstrap--test-autoload-result nil)

(ert-deftest bootstrap/startup-operation-resolves-autoload-arity ()
  "Resolve unloaded autoloads before choosing the operation argument."
  (let ((file (make-temp-file "bootstrap-autoload-" nil ".el"))
        (bootstrap--test-autoload-result nil))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "(defun bootstrap--test-autoload-zero () "
                    "(setq bootstrap--test-autoload-result 'zero))\n"
                    "(defun bootstrap--test-autoload-mode (&optional arg) "
                    "(setq bootstrap--test-autoload-result arg))\n"))
          (autoload 'bootstrap--test-autoload-zero file)
          (autoload 'bootstrap--test-autoload-mode file)
          (sprite--execute-startup-operation 'bootstrap--test-autoload-zero)
          (should (eq bootstrap--test-autoload-result 'zero))
          (sprite--execute-startup-operation 'bootstrap--test-autoload-mode)
          (should (eq bootstrap--test-autoload-result 1)))
      (fmakunbound 'bootstrap--test-autoload-zero)
      (fmakunbound 'bootstrap--test-autoload-mode)
      (delete-file file))))

(ert-deftest bootstrap/run-enable-modes-hook-catches-errors ()
  "Errors in individual hook functions are caught and iteration continues."
  (let* ((order nil)
         (done nil)
         (noninteractive t)
         (test-hook (list (lambda (arg) (push 'f1 order))
                          (lambda () (error "simulated mode failure"))
                          (lambda (arg) (push 'f3 order)))))
    (sprite-run-startup-operations test-hook :on-done (lambda () (setq done t)))
    (should (equal '(f1 f3) (nreverse order)))
    (should (eq t done))))

(ert-deftest bootstrap/deferred-mcp-operation-runs-on-agent-shell-activation ()
  "The MCP initializer and bridge are deferred to agent-shell activation."
  (should (memq 'cmdr-agent-shell-mcpkit-setup
                (cmdr-spec-activate-hook (cmdr-spec-get 'agent-shell)))))

(ert-deftest bootstrap/post-late-startup-runs-package-operations-in-order ()
  "Maintenance runs package operations in order from an idle timer."
  (arch-elpa-register-groups)
  (require 'elpaish)
  (require 'sprite-batch)
  (should-not (fboundp 'bootstrap-schedule-maintenance))
  (let ((entry (seq-find (lambda (e)
                           (and (consp e)
                                (eq (car-safe (plist-get e :form)) 'sprite-run-batch)))
                         sprite-startup-operations)))
    (should entry)
    (should (eq (plist-get entry :interactive-only) t))
    (let ((order nil)
          (timers nil)
          (noninteractive nil))
      (cl-letf (((symbol-function 'run-with-idle-timer)
                 (lambda (_secs _repeat fn &rest _)
                   (push fn timers)
                   fn))
                ((symbol-function 'cancel-timer) #'ignore)
                ((symbol-function 'arch-elpa-register-groups)
                 (lambda (&optional _) (push 'register order)))
                ((symbol-function 'arch-elpa-install-packages)
                 (lambda (&rest args)
                   (should (plist-get args :async))
                   (push 'install order)))
                ((symbol-function 'arch-elpa-refresh-package-quickstart-async)
                 (lambda (&optional _) (push 'refresh order)))
                ((symbol-function 'builder-emacs-conf-native-compile-all)
                 (lambda () (push 'compile order))))
        (sprite-batch--execute-operation entry '(1))
        (should (consp timers))
        (should-not order)
        (while timers
          (let ((step (pop timers)))
            (funcall step)))
        (should (equal (reverse order) '(register install refresh compile)))))
    (let ((order nil)
          (timers nil)
          (noninteractive t))
      (cl-letf (((symbol-function 'run-with-idle-timer)
                 (lambda (&rest _) (push 'timer timers)))
                ((symbol-function 'arch-elpa-install-packages)
                 (lambda (&rest _) (push 'install order)))
                ((symbol-function 'arch-elpa-refresh-package-quickstart-async)
                 (lambda (&optional _) (push 'refresh order)))
                ((symbol-function 'builder-emacs-conf-native-compile-all)
                 (lambda () (push 'compile order))))
        (sprite-batch--execute-operation entry '(1))
        (should-not timers)
        (should-not order)))))

(ert-deftest bootstrap/steady-state-gc-thresholds-set-before-startup-batch ()
  "Early init raises GC thresholds, and the startup batch runs from the startup hook."
  (let ((output (shell-command-to-string
                 (format "%s -Q --batch -l %s --eval %s"
                         (shell-quote-argument (expand-file-name invocation-name invocation-directory))
                         (shell-quote-argument (expand-file-name "early-init.el" user-emacs-directory))
                         (shell-quote-argument "(princ (format \"%S %S\" gc-cons-threshold gc-cons-percentage))")))))
    (should (string-match "\\([0-9]+\\) \\([0-9.]+\\)\\'" output))
    (should (>= (string-to-number (match-string 1 output)) (* 64 1024 1024)))
    (should (> (string-to-number (match-string 2 output)) 0.1)))
  (should (memq 'sprite-startup-run (default-value 'emacs-startup-hook))))

(ert-deftest bootstrap/frame-alpha-preserves-configured-default ()
  "Apply an existing default opacity to a frame without an explicit value."
  (let ((default-frame-alist '((alpha . 87)))
        (applied nil))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
              ((symbol-function 'frame-parameter) (lambda (&rest _) nil))
              ((symbol-function 'set-frame-parameter)
               (lambda (_frame parameter value) (setq applied (cons parameter value)))))
      (ensure-frame-opacity)
      (should (equal applied '(alpha . 87)))
      (should (equal default-frame-alist '((alpha . 87)))))))

(ert-deftest bootstrap/run-enable-modes-hook-cancel ()
  "Cancellation function halts pending execution in interactive mode."
  (let* ((order nil)
         (noninteractive nil)
         (test-hook (list (lambda (arg) (push 'f1 order))
                          (lambda (arg) (push 'f2 order))))
         (cancel-fn (sprite-run-startup-operations test-hook :delay 10.0)))
    (funcall cancel-fn)
    (should (null order))))

(ert-deftest bootstrap/with-gc-suppressed-schedules-idle-gc ()
  "with-gc-suppressed schedules an idle GC timer instead of blocking."
  (load-file (expand-file-name "early-init.el" user-emacs-directory))
  (let ((noninteractive nil))
    (when (timerp bootstrap--gc-idle-timer)
      (cancel-timer bootstrap--gc-idle-timer)
      (setq bootstrap--gc-idle-timer nil))
    (unwind-protect
        (progn
          (with-gc-suppressed (+ 1 1))
          (should (timerp bootstrap--gc-idle-timer)))
      (when (timerp bootstrap--gc-idle-timer)
        (cancel-timer bootstrap--gc-idle-timer)
        (setq bootstrap--gc-idle-timer nil)))))

(ert-deftest bootstrap/optimize-quickstart-transforms-correctly ()
  "Test that arch-elpa-optimize-quickstart-file streamlines quickstart contents."
  (let ((tmp-file (make-temp-file "test-quickstart-" nil ".el")))
    (unwind-protect
        (progn
          (with-temp-file tmp-file
            (insert ";;; Quickstart\n\n")
            (insert "(let* ((load-file-name \"/tmp/dummy/pkg-autoloads.el\")(load-true-file-name load-file-name))\n")
            (insert "  (add-to-list 'load-path (or (and load-file-name (directory-file-name (file-name-directory load-file-name))) (car load-path)))\n")
            (insert "  (register-definition-prefixes \"pkg\" '(\"pkg-\" \"pkg/\"))\n")
            (insert "  (autoload 'pkg-fn \"pkg\" \"This is a docstring\" t)\n")
            (insert "  (provide 'pkg-autoloads)\n)\n\x0c\n"))
          (arch-elpa-optimize-quickstart-file tmp-file)
          (with-temp-buffer
            (insert-file-contents tmp-file)
            (let ((content (buffer-string)))
              (should (string-match-p "(setq load-path" content))
              (should (string-match-p "(append '(\"/tmp/dummy\")" content))
              (should-not (string-match-p "register-definition-prefixes" content))
              (should-not (string-match-p "This is a docstring" content))
              (should-not (string-match-p "provide 'pkg-autoloads" content))
              (should-not (string-match-p "let\*" content))
              (should-not (string-match-p "\x0c" content))
              (should (string-match-p "(autoload 'pkg-fn \"pkg\" nil t)" content)))))
      (when (file-exists-p tmp-file)
        (delete-file tmp-file)))))

(defvar warning-inhibit-types nil)

(ert-deftest bootstrap/quickstart-compilation-is-silent-on-errors ()
  "Compiler errors during quickstart refresh do not display or log warnings."
  (require 'bytecomp)
  (require 'warnings)
  (let ((file (make-temp-file "quickstart-error-" nil ".el"))
        (byte-compile-log-buffer " *quickstart-test-compile-log*")
        (warning-inhibit-types nil)
        (warning-suppress-types nil)
        (warning-suppress-log-types nil))
    (unwind-protect
        (progn
          (with-temp-file file (insert ";;; -*- lexical-binding: t; -*-\n(\n"))
          (arch-elpa--package-quickstart-refresh-optimize
           (lambda () (byte-compile-file file)))
          (when-let* ((buffer (get-buffer byte-compile-log-buffer)))
            (with-current-buffer buffer
              (should-not (string-match-p "Error:" (buffer-string))))))
      (when-let* ((buffer (get-buffer byte-compile-log-buffer)))
        (kill-buffer buffer))
      (delete-file file))))

(ert-deftest bootstrap/package-quickstart-stale-p-detects-missing-elc ()
  "Test that stale-p returns non-nil when the .elc file is missing."
  (require 'arch-elpa-bootstrap)
  (let* ((tmp-el (make-temp-file "test-qs-" nil ".el"))
         (package-quickstart-file tmp-el))
    (unwind-protect
        (should (arch-elpa-package-quickstart-stale-p))
      (when (file-exists-p tmp-el) (delete-file tmp-el)))))

(ert-deftest bootstrap/initialize-packages-unbound-warning-inhibit-types ()
  "Package initialization binds `warning-inhibit-types' dynamically when unbound."
  (let ((was-bound (default-boundp 'warning-inhibit-types))
        (saved (and (default-boundp 'warning-inhibit-types)
                    (default-value 'warning-inhibit-types)))
        (observed nil))
    (unwind-protect
        (progn
          (makunbound 'warning-inhibit-types)
          (cl-letf (((symbol-function 'load)
                     (lambda (&rest _)
                       (setq observed (bound-and-true-p warning-inhibit-types))
                       t))
                    ((symbol-function 'sprite-state-configure) #'ignore))
            (bootstrap-initialize-packages))
          (should (equal observed '((files missing-lexbind-cookie)))))
      (if was-bound
          (set-default 'warning-inhibit-types saved)
        (makunbound 'warning-inhibit-types)))))

(ert-deftest bootstrap/initialize-packages-loads-elc-when-present ()
  "Load precompiled quickstart .elc directly without activation or installs."
  (let* ((tmp-base (make-temp-file "test-qs-" nil ".el"))
         (tmp-elc (concat (file-name-sans-extension tmp-base) ".elc"))
         (package-quickstart-file tmp-base)
         (loaded nil))
    (with-temp-file tmp-elc
      (insert ";;; quickstart elc dummy\n"))
    (unwind-protect
        (cl-letf (((symbol-function 'load)
                   (lambda (file &rest _)
                     (should-not load-prefer-newer)
                     (push file loaded)
                     t))
                  ((symbol-function 'package-activate-all)
                   (lambda () (ert-fail "package-activate-all should not be called")))
                  ((symbol-function 'arch-elpa-install-packages)
                   (lambda (&rest _) (ert-fail "arch-elpa-install-packages should not be called"))))
          (bootstrap-initialize-packages)
          (should (equal loaded (list (file-name-sans-extension tmp-base)))))
      (when (file-exists-p tmp-base) (delete-file tmp-base))
      (when (file-exists-p tmp-elc) (delete-file tmp-elc)))))

(ert-deftest bootstrap/initialize-packages-rebuilds-newer-source-later ()
  "Load compiled quickstart and let the later freshness check detect source."
  (let* ((source (make-temp-file "test-qs-" nil ".el"))
         (compiled (concat (file-name-sans-extension source) ".elc"))
         (package-quickstart-file source)
         (arch-elpa-quickstart-rebuild-needed nil)
         (loaded nil))
    (unwind-protect
        (progn
          (with-temp-file compiled (insert "old"))
          (set-file-times compiled (seconds-to-time 100))
          (cl-letf (((symbol-function 'load)
                     (lambda (file &rest _)
                       (should-not load-prefer-newer)
                       (setq loaded file) t)))
            (bootstrap-initialize-packages)
            (should (equal loaded (file-name-sans-extension source)))
            (should-not arch-elpa-quickstart-rebuild-needed)
            (should (arch-elpa-package-quickstart-stale-p))))
      (delete-file source)
      (delete-file compiled))))

(ert-deftest bootstrap/quickstart-load-error-activates-packages ()
  "A broken quickstart is not retried and requests a rebuild."
  (let ((package-quickstart-file (make-temp-file "test-qs-" nil ".el"))
        (arch-elpa-quickstart-rebuild-needed nil)
        (activated nil))
    (unwind-protect
        (cl-letf (((symbol-function 'load) (lambda (&rest _) (error "broken")))
                  ((symbol-function 'package-activate-all)
                   (lambda ()
                     (should-not (file-exists-p package-quickstart-file))
                     (should-not (file-exists-p (concat package-quickstart-file "c")))
                     (setq activated t))))
          (bootstrap-initialize-packages)
          (should activated)
          (should arch-elpa-quickstart-rebuild-needed))
      (delete-file package-quickstart-file))))

(ert-deftest bootstrap/quickstart-load-error-does-not-retry ()
  "Package activation does not load the failed quickstart again."
  (require 'package)
  (let ((package-quickstart-file (make-temp-file "test-qs-" nil ".el"))
        (package-activated-list nil)
        (arch-elpa-quickstart-rebuild-needed nil)
        (loads 0)
        (activations 0))
    (unwind-protect
        (cl-letf (((symbol-function 'load)
                   (lambda (&rest _) (setq loads (1+ loads)) (error "broken")))
                  ((symbol-function 'package--activate-all)
                   (lambda () (setq activations (1+ activations)))))
          (bootstrap-initialize-packages)
          (should (= loads 1))
          (should (= activations 1)))
      (delete-file package-quickstart-file))))

(ert-deftest bootstrap/initialize-packages-loads-el-when-present ()
  "Load source quickstart .el directly when .elc is absent."
  (let* ((tmp-el (make-temp-file "test-qs-" nil ".el"))
         (package-quickstart-file tmp-el)
         (loaded nil))
    (unwind-protect
        (cl-letf (((symbol-function 'load)
                   (lambda (file &rest _)
                     (push file loaded)
                     t))
                  ((symbol-function 'package-activate-all)
                   (lambda () (ert-fail "package-activate-all should not be called")))
                  ((symbol-function 'arch-elpa-install-packages)
                   (lambda (&rest _) (ert-fail "arch-elpa-install-packages should not be called"))))
          (bootstrap-initialize-packages)
          (should (equal loaded (list (file-name-sans-extension tmp-el)))))
      (when (file-exists-p tmp-el) (delete-file tmp-el)))))

(ert-deftest bootstrap/initialize-packages-no-quickstart-with-populated-elpa ()
  "Start without quickstart activates packages and delegates `arch' check to `package-install'."
  (let* ((tmp-qs (make-temp-name (expand-file-name "test-qs-none-" temporary-file-directory)))
         (package-quickstart-file tmp-qs)
         (activated nil)
         (install-pkg nil)
         (installed nil))
    (cl-letf (((symbol-function 'package-activate-all)
               (lambda () (setq activated t)))
              ((symbol-function 'package-refresh-contents)
               (lambda (&rest _args) (ert-fail "package-refresh-contents should not be called directly")))
              ((symbol-function 'package-install)
               (lambda (pkg) (setq install-pkg pkg)))
              ((symbol-function 'arch-elpa-install-packages)
               (lambda (&rest args) (setq installed args))))
      (bootstrap-initialize-packages)
      (should activated)
      (should (eq install-pkg 'arch))
      (should (equal installed '(:sync t))))))

(ert-deftest bootstrap/initialize-packages-no-quickstart-without-populated-elpa ()
  "Cold start without quickstart activates packages, ensures `arch', and installs packages."
  (let* ((tmp-qs (make-temp-name (expand-file-name "test-qs-none-" temporary-file-directory)))
         (package-quickstart-file tmp-qs)
         (events nil))
    (cl-letf (((symbol-function 'package-activate-all)
               (lambda () (push 'activate-all events)))
              ((symbol-function 'package-refresh-contents)
               (lambda (&rest _args) (ert-fail "package-refresh-contents should not be called directly")))
              ((symbol-function 'package-install)
               (lambda (pkg) (push `(package-install ,pkg) events)))
              ((symbol-function 'arch-elpa-install-packages)
               (lambda (&rest args)
                 (push `(arch-elpa-install-packages ,@args) events))))
      (bootstrap-initialize-packages)
      (should (equal (reverse events)
                     '(activate-all
                       (package-install arch)
                       (arch-elpa-install-packages :sync t)))))))

(ert-deftest bootstrap/set-frame-font-interactive-uses-annotated-completing-read ()
  "Interactively calling `set-frame-font' uses `annotated-completing-read-font-name'."
  (let ((acr-called nil)
        (orig-called nil))
    (cl-letf (((symbol-function 'annotated-completing-read-font-name)
               (lambda (&rest _) (setq acr-called t) "Monospace"))
              ((symbol-function 'set-frame-font)
               (lambda (font &rest _) (setq orig-called font))))
      (advice-add 'set-frame-font :around #'cmdr-set-frame-font-interactive)
      (unwind-protect
          (progn
            (call-interactively #'set-frame-font)
            (should acr-called)
            (should (equal "Monospace" orig-called)))
        (advice-remove 'set-frame-font #'cmdr-set-frame-font-interactive)))))

(defvar bootstrap--test-shared-setting nil)

(ert-deftest bootstrap/cross-package-settings-defcustom-lists ()
  "Each package exposes a `*-settings' defcustom alist and restores prior values."
  (require 'eglox)
  (require 'eglox-project)
  (require 'minaid)
  (require 'hud-modeline)
  (require 'sprite-state)
  (should (listp eglox-settings))
  (should (listp eglox-project-settings))
  (should (listp minaid-settings))
  (should (listp hud-modeline-settings))
  (should (listp sprite-state-settings))
  (set-default 'bootstrap--test-shared-setting 'baseline)
  (let ((eglox--saved-settings nil)
        (eglox-settings '((bootstrap--test-shared-setting . updated))))
    (unwind-protect
        (progn
          (eglox--apply-settings)
          (should (eq (default-value 'bootstrap--test-shared-setting) 'updated))
          (eglox--restore-settings)
          (should (eq (default-value 'bootstrap--test-shared-setting) 'baseline)))
      (eglox--restore-settings)
      (set-default 'bootstrap--test-shared-setting nil))))

(ert-deftest bootstrap/cross-package-lifecycle-and-disabled-eglot-minaid-flows ()
  "Exercise recentf, central project cache, and HUD frame title with Eglot and Minaid disabled."
  (require 'sprite-state)
  (require 'eglox-project)
  (require 'eglox)
  (require 'minaid)
  (require 'hud-modeline)
  (let* ((tmp-root (file-name-as-directory (make-temp-file "cross-pkg-test-" t)))
         (state-root (file-name-as-directory (expand-file-name "state" tmp-root)))
         (cache-dir (file-name-as-directory (expand-file-name "cache" tmp-root)))
         (proj-dir (file-name-as-directory (expand-file-name "proj" tmp-root)))
         (proj-file (expand-file-name "main.py" proj-dir))
         (user-emacs-directory tmp-root)
         (sprite--established-instance-root nil)
         (sprite--established-state-layout nil)
         (sprite-state--established-state-root nil)
         (sprite-state-layout 'flat)
         (savehist-file (expand-file-name "history.el" state-root))
         (recentf-save-file (expand-file-name "recentf.el" state-root))
         (projectile-known-projects-file (expand-file-name "projectile-bookmarks.eld" state-root))
         (projectile-frecency-file (expand-file-name "projectile-frecency.eld" state-root))
         (hitl-plan-directory (file-name-as-directory (expand-file-name "hitl" state-root)))
         (custom-file (expand-file-name "custom.el" state-root))
         (eglox-project-cache-directory cache-dir)
         (eglox-lsp-enabled nil)
         (treesit-auto-install-grammar 'never)
         (sprite-state-desktop-enabled nil)
         (sprite-state-recentf-enabled t)
         (sprite-state-recentf-deferred nil)
         (sprite-state-locks-enabled nil)
         (sprite-state-auto-save-enabled nil)
         (was-state (bound-and-true-p sprite-state-global-mode))
         (was-eglox (bound-and-true-p eglox-global-mode))
         (was-proj (bound-and-true-p eglox-project-mode))
         (was-minaid (bound-and-true-p minaid-mode))
         (was-hud (bound-and-true-p hud-modeline-mode)))
    (unwind-protect
        (progn
          (make-directory state-root t)
          (make-directory cache-dir t)
          (make-directory proj-dir t)
          (write-region "" nil (expand-file-name ".projectile" proj-dir) nil 'silent)
          (write-region "x = 1\n" nil proj-file nil 'silent)
          (when was-minaid (minaid-mode -1))
          (when was-eglox (eglox-global-mode -1))
          (when was-proj (eglox-project-mode -1))
          (when was-state (sprite-state-global-mode -1))
          (when was-hud (hud-modeline-mode -1))
          ;; Enable state, eglox (with LSP disabled), and HUD while Minaid remains off:
          (sprite-state-global-mode 1)
          (eglox-global-mode 1)
          (hud-modeline-mode 1)
          ;; Repeat enablement to verify no duplicate advice/hooks:
          (sprite-state-global-mode 1)
          (eglox-global-mode 1)
          (hud-modeline-mode 1)
          (should-not (bound-and-true-p minaid-mode))
          (should (bound-and-true-p recentf-mode))
          ;; Exercise file visit -> activates eglox-project-mode via prog-mode-hook + recentf + central projectile cache:
          (let ((buf (find-file-noselect proj-file)))
            (unwind-protect
                (with-current-buffer buf
                  (should (bound-and-true-p eglox-project-mode))
                  (should (advice-member-p #'eglox-project--cache-file 'projectile-project-cache-file))
                  (recentf-add-file proj-file)
                  (should (member (expand-file-name proj-file)
                                  (seq-map #'expand-file-name recentf-list)))
                  (let ((cfile (projectile-project-cache-file proj-dir)))
                    (should (string-prefix-p cache-dir cfile))
                    (projectile-serialize '("main.py") cfile)
                    (should (file-exists-p cfile))
                    (should-not (file-exists-p (expand-file-name ".projectile-cache.eld" proj-dir)))))
              (kill-buffer buf)))
          ;; Exercise HUD frame title with Sprite identity:
          (let ((sprite-instance-id "test-inst"))
            (should (string-match-p "test-inst" (hud-modeline--frame-title))))
          ;; Teardown all modes cleanly:
          (hud-modeline-mode -1)
          (eglox-global-mode -1)
          (sprite-state-global-mode -1)
          (should-not (advice-member-p #'eglox-project--cache-file 'projectile-project-cache-file)))
      (when (timerp sprite-state--desktop-timer)
        (cancel-timer sprite-state--desktop-timer)
        (setq sprite-state--desktop-timer nil))
      (when (timerp sprite-state--recentf-timer)
        (cancel-timer sprite-state--recentf-timer)
        (setq sprite-state--recentf-timer nil))
      (when (boundp 'savehist-timer)
        (when (timerp savehist-timer)
          (cancel-timer savehist-timer)
          (setq savehist-timer nil)))
      (when was-state (sprite-state-global-mode 1))
      (when was-proj (eglox-project-mode 1))
      (when was-eglox (eglox-global-mode 1))
      (when was-minaid (minaid-mode 1))
      (when was-hud (hud-modeline-mode 1))
      (delete-directory tmp-root t))))


(provide (quote test-bootstrap))
;;; test-bootstrap.el ends here
