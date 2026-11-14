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
;; Sections 1-3 together, 2026-11-13 (emacs_bench.py compare baseline perf-1):
;; startup 1839 -> 1389 ms, restart 4538 -> 2329 ms.
;;
;; What is *not* here: `gc-cons-threshold' during startup and the other
;; long-standing speedups in early-init.el.

;;; Code:

;;;; 1. Tell elpaca where a package's main file is
;;
;; What: `elpaca-recipe-functions' supplies `:main' for packages whose main
;; file is not at the top of their repository.
;;
;; Why: elpaca finds a package's main file (to read Package-Requires) with
;; `directory-files' at the top of the source dir and, failing that, a recursive
;; walk of the *entire* checkout, in Lisp, on every start.  Two packages here
;; live inside a huge repository: cmake-mode inside CMake's own (261 MB, 36k
;; files; the walk alone was ~310 ms) and track-changes inside a clone of Emacs
;; itself.  Declaring `:main' makes elpaca skip the walk.
;;
;; Saved: ~320 ms of startup (elpaca--directory-files-recursively, self time:
;; 327 -> 9 ms).
;;
;; Delete when: elpaca caches the answer across sessions, or cmake-mode /
;; track-changes stop being installed from a monorepo.  (track-changes ships
;; with Emacs 31; `:ensure nil' on it would drop the Emacs clone entirely, at
;; the cost of running the built-in version.)
;;
;; To find the next one: `emacs_bench.py profile --functions elpaca' and look
;; at `elpaca--directory-files-recursively'.

(defvar perf/elpaca-main-files
  '(("cmake-mode"    . "Auxiliary/cmake-mode.el")
    ("track-changes" . "lisp/emacs-lisp/track-changes.el"))
  "Alist of elpaca package name to its main file, relative to the source dir.")

(defun perf/elpaca-main-file (recipe)
  "Return `(:main FILE)' for RECIPE if `perf/elpaca-main-files' knows it."
  (when-let* ((name (or (plist-get recipe :package)
                        (and (plist-get recipe :id) (symbol-name (plist-get recipe :id)))))
              (main (cdr (assoc name perf/elpaca-main-files))))
    (list :main main)))

(add-hook 'elpaca-recipe-functions #'perf/elpaca-main-file)

;;;; 2. auto-dark: ask Emacs for the system appearance, not System Events
;;
;; What: make `auto-dark--is-dark-mode-ns' read `ns-system-appearance'.
;;
;; Why: on macOS auto-dark decides light or dark at startup by running an
;; AppleScript ("tell application System Events to ... dark mode") in-process.
;; That call alone took ~300 ms, on the main thread, before the first frame is
;; usable.  Emacs already tracks the appearance natively and keeps it current,
;; so it answers instantly (checked: same answer as the AppleScript).
;; The original is still the fallback when the variable is nil, so a build that
;; does not provide it behaves as before.
;;
;; Saved: ~320 ms of startup (auto-dark's use-package :init: 332 -> 14 ms).
;;
;; Delete when: auto-dark reads `ns-system-appearance' itself.

(defun perf/auto-dark-ns-appearance (orig)
  "Answer `auto-dark--is-dark-mode-ns' from `ns-system-appearance' when set."
  (if (and (boundp 'ns-system-appearance) ns-system-appearance)
      (eq ns-system-appearance 'dark)
    (funcall orig)))

(advice-add 'auto-dark--is-dark-mode-ns :around #'perf/auto-dark-ns-appearance)

;;;; 3. treemacs: save its workspace without visiting a buffer
;;
;; What: run `treemacs--persist' with the mode and save machinery switched off.
;;
;; Why: treemacs saves its 68-byte workspace file (var/treemacs/persist.org)
;; from `kill-emacs-hook' by visiting it with `find-file-noselect' and calling
;; `save-buffer'.  Because the file is called .org that starts Org mode, then
;; `find-file-hook', `after-change-major-mode-hook' (where the global minor
;; modes enable themselves and add buffer-local save hooks) and
;; `before-save-hook' run, loading much of the config for the first time in a
;; fresh session.  It was the largest single item in a restart.
;; Switching those off for the duration leaves the save itself.
;;
;; Saved: ~1.4 s of every restart (treemacs--persist 2128 -> 748 ms).  The
;; 748 ms left is inside `basic-save-buffer' and not yet explained.
;;
;; Delete when: treemacs writes the file with `write-region'.

(defun perf/treemacs-persist-bare (fn)
  "Call FN, treemacs's persist, without mode or save hooks on its buffer."
  (let ((auto-mode-alist nil)
        (enable-local-variables nil)
        (find-file-hook nil)
        (after-change-major-mode-hook nil)
        (change-major-mode-after-body-hook nil)
        (before-save-hook nil)
        (after-save-hook nil))
    (funcall fn)))

(advice-add 'treemacs--persist :around #'perf/treemacs-persist-bare)

(provide 'init-perf)
;;; init-perf.el ends here
