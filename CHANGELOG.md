# Changelog

## master (unreleased)

### Changes

- [candid82/joker#196](https://github.com/candid82/joker/issues/196): Enable `apropos` and `ns-vars` for Joker REPLs.
- [#40](https://github.com/clojure-emacs/inf-clojure/issues/40): Run the REPL over a pipe instead of a pty by default, as long lines of code hang a REPL that's connected to a pty (set the new `inf-clojure-process-connection-type` to `pty` to get the old behaviour back).
- [#228](https://github.com/clojure-emacs/inf-clojure/pull/228): Drop support for `boot` (abandonware).
- [#231](https://github.com/clojure-emacs/inf-clojure/pull/231): `inf-clojure-restart` reuses the REPL's startup command, type and directory instead of asking for the command again (use a prefix argument to be asked).

### Bugs fixed

- [#226](https://github.com/clojure-emacs/inf-clojure/pull/226): Fix duplicate prompts showing up in the REPL after eldoc, arglists and completion queries.
- [#216](https://github.com/clojure-emacs/inf-clojure/issues/216): Fix pressing `RET` on an empty line in the REPL not giving you a fresh prompt.
- [#91](https://github.com/clojure-emacs/inf-clojure/issues/91): Strip ANSI escape sequences from the REPL's answers to eldoc, arglists and completion queries.
- [#232](https://github.com/clojure-emacs/inf-clojure/pull/232): Fix `inf-clojure-socket-repl` trying to connect again whenever the socket server printed another prompt.
- [#227](https://github.com/clojure-emacs/inf-clojure/pull/227): Fix every REPL command erroring out in REPLs started via `lein repl`.
- [#227](https://github.com/clojure-emacs/inf-clojure/pull/227): Fix eldoc flooding the REPL with reader errors when the symbol at point is incomplete (e.g. `str/`).
- [#227](https://github.com/clojure-emacs/inf-clojure/pull/227): Fix eldoc and completion swallowing the result of an evaluation that is still running; they now wait until the REPL is idle.
- [#227](https://github.com/clojure-emacs/inf-clojure/pull/227): Fix `completion-at-point` signaling an error in Clojure buffers when no REPL is running.
- [#229](https://github.com/clojure-emacs/inf-clojure/pull/229): Fix `inf-clojure-eval-buffer` removing the buffer's narrowing.
- [#229](https://github.com/clojure-emacs/inf-clojure/pull/229): Fix eval commands stripping trailing whitespace inside multi-line string literals.
- [#229](https://github.com/clojure-emacs/inf-clojure/pull/229): Fix `inf-clojure-minor-mode` leaving its completion and eldoc functions in place when turned off, and hiding completion functions added globally later.

## 3.4.0 (2026-02-27)

### New features

- [#57](https://github.com/clojure-emacs/inf-clojure/issues/57): Add `inf-clojure-show-var-meta` command (`C-c C-S-m`) to display a var's metadata.
- [#205](https://github.com/clojure-emacs/inf-clojure/issues/205): Add `inf-clojure-eval-ns-aware` option for namespace-aware evaluation.

### Changes

- Unify `reload` and `reload-all` forms with `inf-clojure-repl-features`, enabling per-REPL-type dispatch. The standalone `inf-clojure-reload-form` and `inf-clojure-reload-all-form` defcustoms have been removed.
- Deduplicate Clojure-family REPL feature definitions via a shared base alist.
- [#143](https://github.com/clojure-emacs/inf-clojure/issues/143): `inf-clojure-show-arglists` now displays results in the REPL buffer instead of the minibuffer.
- Drop support for `lein-clr` (abandonware).
- Use the modern `eldoc-documentation-functions` hook instead of the deprecated `eldoc-documentation-function`.
- Remove unused `inf-clojure-chomp` function.

### Bugs fixed

- Fix `inf-clojure-connected-p` to check for a live process.
- Fix truncated autoload cookie on `inf-clojure-connect`.
- Fix `prefix-arg` vs `current-prefix-arg` in REPL startup.
- Fix `inf-clojure--clojure-buffer-p` to work on Emacs 28-29 (`derived-mode-p` does not accept a list before Emacs 30).
- [#219](https://github.com/clojure-emacs/inf-clojure/issues/219): Fix `project-root` error when no project is detected (e.g. Squint REPL outside a project).
- [#136](https://github.com/clojure-emacs/inf-clojure/issues/136): Fix preoutput filter to handle chunked comint output correctly, preventing spurious newlines (#153) and improving reliability of output filtering.
- Fix node-babashka auto-detection by adding its startup form entry.
- [#149](https://github.com/clojure-emacs/inf-clojure/issues/149): Show confirmation message after `inf-clojure-set-ns`.

## 3.3.0 (2025-05-25)

### New features

- [#202](https://github.com/clojure-emacs/inf-clojure/issues/202): Add ClojureCLR support.
- [#210](https://github.com/clojure-emacs/inf-clojure/pull/210) Include `inf-clojure-socket-repl` to create a socket REPL and connect to it from inside Emacs.
- [#217](https://github.com/clojure-emacs/inf-clojure/pull/217): Add `clojure-ts-mode` support.

### Changes

- Improve support for multiple forms in the same line by replacing `beginning-of-defun` fn.
- [#204](https://github.com/clojure-emacs/inf-clojure/issues/204): Scroll repl buffer on insert commands
- [#208](https://github.com/clojure-emacs/inf-clojure/pull/208) Display message after setting REPL.
- Require Emacs 28.
- Drop support for Lumo.

## 3.2.1 (2022-07-22)

### Bugs fixed

- Address some small issues with NonGNU ELPA (e.g. missing maintainer metadata).

## 3.2.0 (2022-07-15)

### New features

- [#168](https://github.com/clojure-emacs/inf-clojure/pull/197): New helper function `inf-clojure-switch-to-recent-buffer` to select the last buffer an inf-clojure process buffer was swapped to from.
- [#187](https://github.com/clojure-emacs/inf-clojure/pull/197): New defcustom `inf-clojure-enable-eldoc` to disable eldoc interaction.

### Bugs fixed

- [#185](https://github.com/clojure-emacs/inf-clojure/issues/185): Improve cmd string splitting.
- [#193](https://github.com/clojure-emacs/inf-clojure/pull/193): Set syntax table in REPL buffer.
- Fix `inf-clojure-display-version` (it wasn't extracting properly the package version).

## 3.1.0 (2021-07-23)

### New features

- [#190](https://github.com/clojure-emacs/inf-clojure/pull/190): Helper function `inf-clojure-set-repl` to select inf-clojure process buffer.
- Auto-enable `inf-clojure-minor-mode` after invoking `inf-clojure`. This behaviour is controlled via `inf-clojure-auto-mode`.
- Include the project name automatically in the REPL buffer name.

### Bugs fixed

- [#152](https://github.com/clojure-emacs/inf-clojure/issues/152): Sanitize should only remove whitespace at the end of a command.
- [#188](https://github.com/clojure-emacs/inf-clojure/pull/188): Handle newlines between forms for `inf-clojure-eval-buffer`.
- [#189](https://github.com/clojure-emacs/inf-clojure/pull/189): Font-lock code inserted in the REPL from a source buffer.

## 3.0.0 (2020-08-01)

### New features

- [#174](https://github.com/clojure-emacs/inf-clojure/pull/174): Invoke `inf-clojure` with a prefix argument to prevent using `inf-clojure-custom-startup` and `inf-clojure-custom-repl-type`.
- Made it possible to add user-defined REPL types (by modifying `inf-clojure-repl-features`).

### Changes

- **(Breaking)*- Restructure massively the configuration. See `inf-clojure-repl-features` for details.
- [#174](https://github.com/clojure-emacs/inf-clojure/pull/174): Set REPL type from startup form or prompt at startup, introduce `inf-clojure-custom-repl-type` defcustom.
- [#173](https://github.com/clojure-emacs/inf-clojure/issues/173): Use clojure-mode's project detection instead of duplicate version in inf-clojure.

### Bugs fixed

- [#178](https://github.com/clojure-emacs/inf-clojure/issues/178): Ensure a valid directory is used when starting process.

## 2.2.0 (2020-04-15)

### New features

- [#170](https://github.com/clojure-emacs/inf-clojure/pull/170): Add insert defun and last sexp commands.
- [#160](https://github.com/clojure-emacs/inf-clojure/pull/160): Support [Joker](https://joker-lang.org/).

### Bugs fixed

- [#164](https://github.com/clojure-emacs/inf-clojure/pull/164): Fix for eldoc-mode on ClojureCLR.
- [#135](https://github.com/clojure-emacs/inf-clojure/pull/135): Improve command sanitation code.
- Fix `info-clojure-apropos`.

## 2.1.0 (2018-01-02)

### New Features

- [#114](https://github.com/clojure-emacs/inf-clojure/pull/114): Introduce `inf-clojure-project-type` defcustom.
- [#117](https://github.com/clojure-emacs/inf-clojure/pull/117): Introduce `tools.deps` project type and `inf-clojure-tools-deps-cmd`.
- [#122](https://github.com/clojure-emacs/inf-clojure/pull/122): Introduce `inf-clojure-completions-fn` defcustom.
- [#128](https://github.com/clojure-emacs/inf-clojure/pull/128): Expose `inf-clojure-apropos` as `C-c C-S-a` in `inf-clojure-mode` (the REPL).
- [#125](https://github.com/clojure-emacs/inf-clojure/pull/125): Avoid throwing an error for frequent operations like completion.
- [#130](https://github.com/clojure-emacs/inf-clojure/pull/130): Support loading directory locals in our buffers.
- [#129](https://github.com/clojure-emacs/inf-clojure/pull/129): Improve the completion bounds detection (now with keywords).
- [#132](https://github.com/clojure-emacs/inf-clojure/pull/132): Introduce inf-clojure-reload.

### Bugs Fixed

- [#79](https://github.com/clojure-emacs/inf-clojure/pull/82): Eldoc error when running boot repl.
- [#83](https://github.com/clojure-emacs/inf-clojure/pull/85): No such namespace: complete.core in lumo REPL.
- [#93](https://github.com/clojure-emacs/inf-clojure/pull/93): Slow response from inf-clojure (completions, arglists, ...).
- [#101](https://github.com/clojure-emacs/inf-clojure/pull/101): `inf-clojure-set-ns` hangs Emacs.
- [#119](https://github.com/clojure-emacs/inf-clojure/pull/119): Set inf-clojure-buffer REPL type on detect.
- [#120](https://github.com/clojure-emacs/inf-clojure/pull/120): Send REPL string always, even if empty.
- [#128](https://github.com/clojure-emacs/inf-clojure/pull/128): Fix inf-clojure-apropos.
- [#131](https://github.com/clojure-emacs/inf-clojure/pull/131): Add macroexpand forms for Lumo.

## 2.0.1 (2017-05-18)

### Bugs Fixed

- [#77](https://github.com/clojure-emacs/inf-clojure/pull/77): Fix request "Eval expression:" if arglists return is `nil`.

## 2.0.0 (2017-05-01)

### New Features

- [#63](https://github.com/clojure-emacs/inf-clojure/pull/69): Fix spurious process output on init.
- [#57](https://github.com/clojure-emacs/inf-clojure/pull/68): Add `inf-clojure-connect`.
- [#66](https://github.com/clojure-emacs/inf-clojure/pull/56): Add Planck support.
- [#51](https://github.com/clojure-emacs/inf-clojure/pull/51): Commands do not prompt by default anymore, unless they receive a non-nil prefix argument.
- [#44](https://github.com/clojure-emacs/inf-clojure/pull/44): Add REPL types and Lumo support.
- [#50](https://github.com/clojure-emacs/inf-clojure/pull/50): Rename defcustoms to `inf-clojure-*-form` where appropriate.
- [#34](https://github.com/clojure-emacs/inf-clojure/pull/34): Add support for socket REPL connections.
- New interactive command `inf-clojure-display-version`.
- [#42](https://github.com/clojure-emacs/inf-clojure/issues/42): Add a defcustom controlling the window in which the REPL buffer is displayed (`inf-clojure-repl-use-same-window`).
- Font-lock the code in the REPL.
- Handle properly ANSI color escape sequences in the REPL.
- [#41](https://github.com/clojure-emacs/inf-clojure/issues/41): Add a command to quit the REPL (it's bound to `C-c C-q`).
- [#29](https://github.com/clojure-emacs/inf-clojure/issues/29): Add a command to restart the REPL.
- [#31](https://github.com/clojure-emacs/inf-clojure/issues/31): Invoke different init command based on the project type (boot, lein or generic).

### Changes

- Display the REPL in a different window by default (it used to be displayed in the current window).
- [#26](https://github.com/clojure-emacs/inf-clojure/issues/26): Make switching to the REPL optional on `inf-clojure-load-file` (it's now controlled via a prefix argument).
- Removed the `inf-clojure` alias `run-clojure`.

### Bugs Fixed

- [#35](https://github.com/clojure-emacs/inf-clojure/issues/35): Fix prompt being included in input history.

## 1.4.0 (2016-01-17)

### New Features

- [#22](https://github.com/clojure-emacs/inf-clojure/pull/22): Add ElDoc support.
