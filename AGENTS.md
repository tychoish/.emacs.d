# Agent Guidelines: Emacs Configuration

Code style, organization, and development conventions for this config. Elisp-specific
coding rules (naming, list ops, macros, cl-lib restrictions) live in `.claude/rules/lisp.md`.

### Hash Table Access

Never use `gethash`, `puthash`, or `ht.el`. Use `map.el` — it works uniformly across
hash tables, alists, and plists.

| Avoid                             | Use instead                       |
|-----------------------------------|-----------------------------------|
| `(gethash key table)`             | `(map-elt table key)`             |
| `(puthash key val table)`         | `(setf (map-elt table key) val)`  |
| `(ht-get table key)`              | `(map-elt table key)`             |
| `(ht-set table key val)`          | `(setf (map-elt table key) val)`  |
| `(ht-create #'equal)`             | `(make-hash-table :test #'equal)` |
| `(ht-each (lambda (k v) ...) t)`  | `(map-do (lambda (k v) ...) t)`   |

Use `map-into` to build a hash table from a list of cons cells without an explicit loop:

```elisp
(map-into (seq-map (lambda (x) (cons (key-fn x) x)) items)
          '(hash-table :test equal))
```

---

## File Organization

### Module structure

| File                               | Purpose                                                                  |
|------------------------------------|--------------------------------------------------------------------------|
| `early-init.el`                    | GC suppression, timing helpers, native compilation and frame defaults.   |
| `init.el`                          | Entry point, package activation, and module loading.                     |
| `lisp/bootstrap.el`                | Startup operations, state, mode associations, notes and SSH setup.       |
| `lisp/mailx.el`               | Mu4e and mail account configuration, loaded on demand.                   |
| `lisp/setup-agent-shell.el`        | Agent-shell configuration, loaded when agent-shell loads.                |
| `user/*.el`                        | Per-machine overrides. Loaded last; not committed.                       |

Standalone packages are developed in separate checkouts under `~/src/`;
`elpa/` contains installed artifacts. In particular, agent-shell-menu is
part of the `~/src/agent-shell-queue/` repository.

### Every `.el` file must have

```elisp
;;; filename.el --- one-line description -*- lexical-binding: t; -*-

;;; Commentary:
;; Brief description of purpose.

;;; Code:

;; ... content ...

(provide 'filename)
;;; filename.el ends here
```

Lexical binding is mandatory on every file.

---

## Loading and Startup

- Defer everything possible: `use-package` with `:defer t`/`:commands`/`:hook`/`:bind`
  (`:commands` last). **Never use `with-eval-after-load` or `eval-after-load`** — strictly
  prohibited, in any file. For config that needs a package loaded but shouldn't trigger
  loading it, use `use-package` `:config`/`:after`, or a named function on the package's
  mode hook or `add-one-shot-hook`. `declare-function` for deferred packages' functions.
- Load order: `early-init.el` → `init.el` (`with-gc-suppressed`) → `bootstrap` → package
  initialization → `user/*.el`. Mail and
  agent-shell configuration load on demand. Don't add top-level `require` calls to
  `init.el` outside this sequence without a strong reason.
- Dependencies are explicit or absent. Never write optional requires — `(require 'foo nil t)`
  or `(require 'foo nil 'noerror)` — to limit dependency expression: they hide a missing
  dependency until a feature silently does nothing. Either `require` the feature plainly
  (and declare it in `Package-Requires` for packages), or don't require it: rely on
  autoloads, `declare-function`, and `fboundp`/`featurep` guards at the call site, and
  make the skipped path visible (return or log that it was skipped).
- Prefer `add-hook`/`add-one-shot-hook` over calling init functions directly at load time.
- `add-one-shot-hook`: `:function #'sym` (no parens) or `:form (progn ...)` for an
  arbitrary expression — never a call-expression as `:function`.
- `after-first-frame-created` resolves to `server-after-make-frame-hook` (daemon) or
  `window-setup-hook` (otherwise); use it for anything needing a live frame.

---

## Settings and Configuration

- `setq` placement: global/UI settings in `bootstrap.el`; package settings in that
  package's `use-package` `:init`/`:config`; per-buffer via `setq-local` in mode hooks.
  Never set the same variable twice.
- Use `sprite-state-path` for state-dir paths (incorporates hostname/instance name) —
  never hardcode `~/.emacs.d/` paths.
- Don't hand-edit `custom.el`; `custom-file` is a state-path Emacs writes to. Use explicit
  `setq` in the right source file instead.

---

## Performance

- Profile first (`M-x profiler-start`/`-report` or `--with-init-timing` / `logx-view`)
  before adding deferral complexity. Don't optimize speculatively.
- Wrap `require` and timed ops with `logx-time` (using `logx-compile-time-level` to
  compile out to zero runtime cost in normal builds).
- Don't `advice-add` on hot paths (`run-hooks`, etc.) outside active debugging; gate behind
  `init-file-debug` or `logx` debug flags.
- Non-urgent disk writes (desktop/abbrev save) go on `run-with-idle-timer`, not
  `after-save-hook` — idle timers don't fire mid-keypress.

---

## Error Handling

- `user-error` for bad user input/config (no backtrace); `error` for internal invariant
  violations. Validate at public function boundaries; trust internal calls.

---

## Testing

Tests live in `test/`. Run them only in a dedicated sprite or an isolated batch
process; never load or execute tests in the user's Emacs or a shared daemon. New
utilities or DSL macros added to this repo's own `lisp/*.el` files need at least a smoke
test. (Utilities in the separate `xtdlib` package — checked out at `~/src/xtdlib` — are
tested in that package's own repo.) See `eglot-test-at-point.el` for test-runner
integration examples.

---

## Transient Menus

Every key in a `transient-define-prefix` must be unique across all its groups — Transient
doesn't enforce this, so collisions silently shadow and only surface at runtime. Audit
before committing.

---

## Commit and Change Hygiene

- Always work directly on `main` in the primary checkout. Do not create topic
  branches or worktrees for `.emacs.d`; commit only when the user requests it.
- Use Conventional Commits for every commit: `type(scope): subject` or `type: subject`.
- One concern per commit.
- Before committing, run `elisp_validate` (via `builder` on a dedicated sprite) or the isolated
  test suite after your final edit — especially after moving hooks or startup operations
  between `sprite-startup-operations` and `sprite-state-mode-hooks`.
- After changing `bootstrap.el`/`hud-mode.el`, byte-compile with
  `M-x byte-compile-all-user-emacs-files` to catch warnings.
- Removing a keybinding: check other files for references first.
- `user/` is gitignored — machine-specific overrides go there, not in committed files.

---

## Agent development workflow
### Package and Repository Checkout Rule

- **NEVER update files in `~/.emacs.d/elpa/`**. The files under `~/.emacs.d/elpa/` are installed package artifacts; direct edits cause stale `.elc` bytecode conflicts and get lost when packages are re-installed.
- **Always use a separate repository checkout** (e.g., under `~/src/` like `~/src/magit-dash`) for implementation work, bug fixes, and development updates.


### Emacs operations and test isolation

Use MCPkit, or `emacsclient` when MCP is unavailable, for interactive Emacs operations.
Run every test in an agent-owned dedicated sprite or a separate ephemeral Emacs
process (`emacs -Q --batch` or a uniquely named `--fg-daemon`). Verify the sprite's
identity and route to its `target_id`; stop only the sprite or daemon you started.
Never execute ERT in the user's session or a shared agent daemon. A subprocess alone
does not make a synchronous call safe: `builder_run_tests` with `root` and
`elisp_validate` block their hosting daemon while waiting, so invoke them on a
dedicated sprite, not a shared daemon. Always pass `root` to `builder_run_tests`;
without it, that tool runs ERT in its host. For batch tests, invoke Emacs directly.

### Byte-compilation hygiene

Byte-compilation is for catching errors, not producing artifacts — always delete the
resulting `.elc`. Use `builder.el`'s checks rather than calling `byte-compile-file`/`load`
directly; see their docstrings for details. Two independent isolation transports exist —
pick by what you're ruling out, and don't layer one on the other:

- **Subprocess** (`builder-emacs-conf-byte-compile-and-delete-artifact`,
  `-load-check`, `-elisp-package-test-isolated`, plus non-blocking
  `-async-byte-compile-check`): a throwaway `emacs --batch` with only `lisp/` on
  `load-path`. Catches a missing `require` this session would mask by already having it
  loaded. Returns `t`/`nil`; log lands in `*Compile-Log*`, `*builder-load-check-log*`, or
  `*builder-test-check-log*`.
- **Sprite** (`builder-emacs-conf-sprite-byte-compile-check`, `-sprite-load-check`,
  `-sprite-test-check`): runs in a persistent daemon. For tests, use a dedicated,
  agent-owned sprite, never the user's session or a shared agent daemon. A sprite's
  loaded state can mask missing dependencies; use a fresh batch process to check those.

```sh
emacsclient --eval '(builder-emacs-conf-byte-compile-and-delete-artifact "lisp/foo.el")'
```

Check the log even when this returns `t` — a missing `require` is a warning
("is not known to be defined"), not necessarily a failed compile.

### Reload after changes

After verifying a file compiles cleanly, reload with
`emacsclient --eval '(load-file "/path/to/file.el")'` — changes don't take effect until
reloaded.

### Testing

Bug fixes need a regression test (write it first, so it fails before the fix and passes
after, where possible). New functionality isn't done until the relevant test suite passes
with coverage — not just when the code compiles and appears to work.

### Code Style

Prefer standard library functions over reimplementing basic functionality. `xtdlib` is
generally fine to use, except in annotated-completing-read/agent-shell-queue without
consultation. See `lisp.md` for cl-lib, list iteration, and naming rules.
