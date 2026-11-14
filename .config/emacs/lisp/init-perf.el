;;; init-perf.el --- Startup and shutdown performance workarounds  -*- lexical-binding: t; -*-

;;; Commentary:

;; Overrides of upstream behaviour whose only purpose is to make Emacs start,
;; restart or quit faster: advice on package internals that can silently stop
;; matching after an update.  If a package behaves oddly after an update, look
;; here first.  Required first from init.el, before any package is configured.
;;
;; Rules for adding one:
;;  - Prefer a standard setting or use-package keyword in the package's own
;;    form; this file is for what no option covers.  (Listed at the end of
;;    this commentary, so they are still found from here.)
;;  - Measure it first with `.local/bin/emacs_bench.py' (`ab' to compare, and
;;    `profile --functions PREFIX' to find things), and write the measured
;;    saving in its section.  A workaround without a number is a guess.
;;  - Say what the upstream behaviour is, why it is slow, and when this can be
;;    deleted, so it does not outlive the problem.
;;  - Keep it a named function or a documented block.
;;
;; Numbers are medians from emacs_bench.py on the M-series laptop, macOS GUI,
;; Emacs 31.1, 130-odd elpaca packages, native compilation on.  Startup is
;; process start to idle; restart is `restart-emacs' to the new process idle.
;;
;; The tuning of 2026-11-13 as a whole (emacs_bench.py compare baseline perf-2):
;; startup 1839 -> 1102 ms, restart 4538 -> 1327 ms (shutdown hooks 2435 ->
;; 55 ms).  Besides the two sections below, it was standard settings, each
;; commented where it lives:
;;  - init-langs.el: cmake-mode's `:ensure (:main ...)', so elpaca does not
;;    walk CMake's whole repository for its main file (~320 ms);
;;  - init-eglot.el: eglot-typescript-preset's auto-setup off and setup in
;;    `:config', so its autoloads do not load eglot at startup (~360 ms);
;;  - init-programming.el: track-changes built in, not cloned with all of Emacs;
;;  - init-ext.el: `:defer 1'/`:defer 2' for google-this and atomic-chrome
;;    (~15 ms under elpaca, whose menu code loads url anyway; 47 + 74 ms under
;;    package.el);
;;  - early-init.el: the eln-cache redirect moved above everything compiled
;;    (elpaca had been native-compiling its own files on every start).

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
;; changes; only this initial check goes through AppleScript).  No setting
;; covers it: `auto-dark-detection-method' offers applescript, osascript, dbus
;; and others, none reading `ns-system-appearance'.  Checked: same answer as
;; the AppleScript.  The original is still the fallback when the variable is
;; nil.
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
;; No option covers it: `treemacs--persist' always visits the file; the only
;; setting is `treemacs-persist-file', and renaming it away from .org would
;; still leave the save machinery.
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

(provide 'init-perf)
;;; init-perf.el ends here
