;;; init-perf.el --- Startup and shutdown performance workarounds  -*- lexical-binding: t; -*-

;;; Commentary:

;; Every workaround whose only purpose is to make Emacs start, restart or quit
;; faster lives in this file, and nowhere else.  If a package behaves oddly
;; after an update, look here first.  Required from early-init.el, because some
;; of these must be in place before package.el evaluates the packages' autoloads.
;;
;; Rules for adding one:
;;  - Measure it first with `.local/bin/emacs_bench.py' (`run --restart', and
;;    `profile --functions package,use-package' to find things), and write the measured
;;    saving in its section.  A workaround without a number is a guess.
;;  - Say what the upstream behaviour is, why it is slow, and when this can be
;;    deleted, so it does not outlive the problem.
;;  - Keep it a named function or a documented block, not a bare lambda
;;    spread over a use-package form.
;;
;; Numbers are medians from emacs_bench.py on the M-series laptop, macOS GUI,
;; Emacs 31.1, 130-odd packages, native compilation on.  Startup is
;; process start to idle; restart is `restart-emacs' to the new process idle.
;;
;; All of it together, plus the eln-cache fix in early-init.el, 2026-11-13
;; (emacs_bench.py compare baseline perf-2): startup 1839 -> 1102 ms, restart
;; 4538 -> 1327 ms (shutdown hooks 2435 -> 55 ms).
;;
;; Those totals include a section that went with elpaca (2026-11): it told
;; elpaca each big checkout's main file (cmake-mode lives inside CMake's
;; repository), so elpaca would not walk all 36k files on every start (~320
;; ms).  package.el installs a package's files only, so nothing walks a
;; checkout.
;;
;; What is *not* here: `gc-cons-threshold' during startup, and the eln-cache
;; redirect at the top of early-init.el (not a workaround, but its position
;; matters: below the old elpaca bootstrap it made elpaca native-compile its
;; own files on every start).

;;; Code:

;;;; 1. auto-dark: ask Emacs for the system appearance, not System Events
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

;;;; 2. treemacs: write its workspace file instead of visiting it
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

;;;; 3. eglot-typescript-preset: set up when eglot loads, not at startup
;;
;; What: turn off the package's auto-setup and run its setup from
;; `with-eval-after-load' eglot.
;;
;; Why: its autoloads file defines a setup function and calls it right away
;; when `after-init-time' is set, and otherwise from `after-init-hook' (under
;; package.el, which activates packages before init, it is the hook; under
;; elpaca it was right away).  Setup `require's the package and eglot, so eglot,
;; jsonrpc, flymake and friends loaded on every start: 363 ms, whatever
;; `:after eglot' on its use-package says.  Its setup only touches eglot's
;; server list, two eglot advices and `project-find-functions', all needed
;; only once eglot runs; it is idempotent.  This must be set before package.el
;; evaluates the autoloads (right after early-init.el), hence here.
;;
;; Saved: ~360 ms of startup (its autoloads: 363 -> under 1 ms).
;;
;; Delete when: the package defers setup to eglot's load itself.

(setq eglot-typescript-preset-auto-setup nil)
(with-eval-after-load 'eglot
  (when (fboundp 'eglot-typescript-preset-setup)
    (eglot-typescript-preset-setup)))

(provide 'init-perf)
;;; init-perf.el ends here
