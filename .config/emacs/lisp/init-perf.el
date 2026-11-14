;;; init-perf.el --- Startup and shutdown performance workarounds  -*- lexical-binding: t; -*-

;;; Commentary:

;; Every workaround whose only purpose is to make Emacs start, restart or quit
;; faster lives in this file, and nowhere else.  If a package behaves oddly
;; after an update, look here first.  Required from early-init.el, because some
;; of these must be in place before elpaca processes its first queue.
;;
;; Rules for adding one:
;;  - Measure it first with `.local/bin/emacs_bench.py' (`run --restart', and
;;    `profile --functions elpaca' to find things), and write the measured
;;    saving in its section.  A workaround without a number is a guess.
;;  - Say what the upstream behaviour is, why it is slow, and when this can be
;;    deleted, so it does not outlive the problem.
;;  - Keep it a named function or a documented block, not a bare lambda
;;    spread over a use-package form.
;;
;; Numbers are medians from emacs_bench.py on the M-series laptop, macOS GUI,
;; Emacs 31.1, 130-odd elpaca packages, native compilation on.  Startup is
;; process start to idle; restart is `restart-emacs' to the new process idle.
;;
;; All of it together, plus the eln-cache fix in early-init.el, 2026-11-13
;; (emacs_bench.py compare baseline perf-2): startup 1839 -> 1102 ms, restart
;; 4538 -> 1327 ms (shutdown hooks 2435 -> 55 ms).
;;
;; What is *not* here: `gc-cons-threshold' during startup, and the eln-cache
;; redirect at the top of early-init.el (not a workaround, but its position
;; matters: below the elpaca bootstrap it made elpaca native-compile its own
;; files on every start).

;;; Code:

;;;; 1. Tell elpaca where a package's main file is
;;
;; What: `elpaca-recipe-functions' supplies `:main' for packages whose main
;; file is not at the top of their repository.
;;
;; Why: elpaca finds a package's main file (to read Package-Requires) with
;; `directory-files' at the top of the source dir and, failing that, a recursive
;; walk of the *entire* checkout, in Lisp, on every start.  cmake-mode lives
;; inside a huge repository, CMake's own (261 MB, 36k files; the walk alone was
;; ~310 ms).  Declaring `:main' makes elpaca skip the walk.  (track-changes,
;; which lived inside a clone of Emacs itself, was the other; it now comes built
;; in, see init-programming.el.)
;;
;; Why a list and not a rule derived from the recipe's `:files': MELPA's
;; default `:files' includes "lisp/*.el" for every package, so a subdirectory
;; in `:files' says nothing about where the main file is.  Only the checkout
;; does, and looking there is the walk this avoids.
;;
;; Saved: ~320 ms of startup (elpaca--directory-files-recursively, self time:
;; 327 -> 9 ms).
;;
;; Delete when: elpaca searches only the recipe's files, or caches the answer
;; across sessions.
;;
;; To find the next one: `emacs_bench.py profile --functions elpaca' and look
;; at `elpaca--directory-files-recursively'.

(defvar perf/elpaca-main-files
  '(("cmake-mode" . "Auxiliary/cmake-mode.el"))
  "Alist of elpaca package name to its main file, relative to the source dir.")

(defun perf/elpaca-main-file (recipe)
  "Return `(:main FILE)' for RECIPE if `perf/elpaca-main-files' knows it."
  (when-let* ((id (plist-get recipe :id))
              (main (cdr (assoc (or (plist-get recipe :package) (symbol-name id))
                                perf/elpaca-main-files))))
    (list :main main)))

(add-hook 'elpaca-recipe-functions #'perf/elpaca-main-file)

;;;; 2. auto-dark: ask Emacs for the system appearance, not System Events
;;
;; What: make `auto-dark--is-dark-mode-ns' read `ns-system-appearance'.
;;
;; Why: on macOS auto-dark decides light or dark at startup by running an
;; AppleScript ("tell application System Events to ... dark mode") in-process.
;; That call alone took ~300 ms, on the main thread, before the first frame is
;; usable.  Emacs already tracks the appearance natively and keeps it current
;; (auto-dark itself listens to `ns-system-appearance-change-functions' for
;; changes; only this initial check goes through AppleScript, which its own
;; FIXME there points at).  Checked: same answer as the AppleScript.  The
;; original is still the fallback when the variable is nil.
;;
;; Saved: ~320 ms of startup (auto-dark's use-package :init: 332 -> 14 ms).
;;
;; Delete when: auto-dark reads `ns-system-appearance' itself.  If this advice
;; silently stops matching (the function is private), the 300 ms comes back:
;; `emacs_bench.py profile' lists auto-dark near the top again.

(defun perf/auto-dark-ns-appearance (orig)
  "Answer `auto-dark--is-dark-mode-ns' from `ns-system-appearance' when set."
  (if (and (boundp 'ns-system-appearance) ns-system-appearance)
      (eq ns-system-appearance 'dark)
    (funcall orig)))

(advice-add 'auto-dark--is-dark-mode-ns :around #'perf/auto-dark-ns-appearance)

;;;; 3. treemacs: write its workspace file instead of visiting it
;;
;; What: while `treemacs--persist' runs, `find-file-noselect' returns a plain
;; buffer and `save-buffer' is a `write-region' of it.
;;
;; Why: treemacs saves its 68-byte workspace file (var/treemacs/persist.org)
;; from `kill-emacs-hook' by visiting it and calling `save-buffer'.  That starts
;; Org mode (the file is .org), runs `find-file-hook', lets the global minor
;; modes enable themselves and add buffer-local save hooks, makes a backup and
;; takes a lock: much of the config loads for the first time, during quit.  It
;; was the largest single item in a restart, 2.1 s.  Switching hooks off one by
;; one left 750 ms in `basic-save-buffer'; replacing the two calls leaves none
;; of that machinery, and stays right when another global mode adds a hook.
;; treemacs writes the same text either way.
;;
;; (Not taken: dropping `treemacs--persist' from `kill-emacs-hook' entirely.
;; treemacs saves on every explicit workspace edit anyway, but then the project
;; shown at boot would be the last one saved explicitly, not the last one that
;; `treemacs-project-follow-mode' showed.)
;;
;; Saved: ~2.1 s of every restart (treemacs--persist: 2128 -> 3 ms).
;;
;; Delete when: treemacs writes the file with `write-region'.

(defun perf/treemacs-persist-plain (fn)
  "Call FN, treemacs's persist, with file visiting and saving made plain."
  (cl-letf (((symbol-function 'find-file-noselect)
             (lambda (&rest _) (generate-new-buffer " *treemacs-persist*")))
            ((symbol-function 'save-buffer)
             (lambda (&rest _)
               (write-region nil nil treemacs-persist-file nil 'silent))))
    (funcall fn)))

(advice-add 'treemacs--persist :around #'perf/treemacs-persist-plain)

;;;; 4. eglot-typescript-preset: set up when eglot loads, not at startup
;;
;; What: turn off the package's auto-setup and run its setup from
;; `with-eval-after-load' eglot.
;;
;; Why: its autoloads file defines a setup function and calls it right away
;; when `after-init-time' is set, which it always is under elpaca (packages
;; activate after init).  Setup `require's the package and eglot, so eglot,
;; jsonrpc, flymake and friends loaded on every start: 363 ms, whatever
;; `:after eglot' on its use-package says.  Its setup only touches eglot's
;; server list, two eglot advices and `project-find-functions', all needed
;; only once eglot runs; it is idempotent.  This must be set before elpaca
;; evaluates the autoloads, hence here.
;;
;; Saved: ~360 ms of startup (its autoloads: 363 -> under 1 ms).
;;
;; Delete when: the package defers setup to eglot's load itself.

(setq eglot-typescript-preset-auto-setup nil)
(with-eval-after-load 'eglot
  (when (fboundp 'eglot-typescript-preset-setup)
    (eglot-typescript-preset-setup)))

;;;; 5. `perf/idle-hook': start what is not needed in the first second later
;;
;; What: a hook run once, from an idle timer half a second after startup has
;; finished.  A use-package form opts in with `:hook (perf/idle . MODE)'
;; instead of `:hook elpaca-after-init'.  Members: google-this-mode and
;; atomic-chrome's server (init-ext.el).
;;
;; Why: both are global and wanted eventually, but neither in the first
;; second.  google-this is the first thing at startup to need url.el:
;; requiring it loads url, url-parse, url-cookie, auth-source, eieio, json and
;; mailcap (~87 ms in batch); atomic-chrome adds websocket and bindat.  The
;; work still happens, a moment after the frame is usable, and only once Emacs
;; has been idle for half a second, so it does not land on the first keys typed.
;;
;; Saved: little under elpaca, ~15 ms of startup (10 paired rounds, +/-13 ms:
;; within noise), because elpaca's own menu code (elpaca-menu-melpa and
;; -elpa) loads url at startup anyway; what is left to defer is google-this
;; itself and websocket.  Under package.el, where nothing else needs url, the
;; two cost 47 and 74 ms (the emacs-no-elpaca branch's measurement).
;;
;; Delete when: never as such; it is the place for anything else that can wait.
;; Move a member back to `elpaca-after-init' if something must be on from the
;; first frame.

(defvar perf/idle-hook nil
  "Run once, from an idle timer, half a second after startup has finished.")

(defun perf/schedule-idle-hook ()
  (run-with-idle-timer 0.5 nil #'run-hooks 'perf/idle-hook))

;; After elpaca's hook, when every use-package :hook form has been evaluated.
(add-hook 'elpaca-after-init-hook #'perf/schedule-idle-hook 90)

(provide 'init-perf)
;;; init-perf.el ends here
