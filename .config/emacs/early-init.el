;;; early-init.el --- Early Emacs config  -*- lexical-binding: t; -*-

;; Benchmark probe: .local/bin/emacs_bench.py sets this to lisp/startup-probe.el
;; in the throwaway instances it spawns.  In a normal start it is one `getenv'.
(when-let* ((probe (getenv "EMACS_STARTUP_PROBE")))
  (load probe nil :nomessage))

;; Machine-specific settings from private-dots.  By full path: early-init.el
;; runs before this directory is on `load-path', so a bare name was never found
;; (and :noerror hid that).
(load (locate-user-emacs-file "early-init-work.el") :noerror :nomessage)

;; https://github.com/emacscollective/no-littering#native-compilation-cache
;; First, before anything compiled is loaded: a file loaded before the redirect
;; is looked up in the default eln-cache/, misses, and is native-compiled again
;; (into var/eln-cache/) on every start.  elpaca's own four files were, each
;; time, when this sat below the elpaca bootstrap.
(startup-redirect-eln-cache
 (convert-standard-filename
  (expand-file-name  "var/eln-cache/" user-emacs-directory)))

(setq my/original-gc-cons-threshold  gc-cons-threshold
      gc-cons-threshold              most-positive-fixnum)
(add-hook 'emacs-startup-hook
          (lambda ()
            (setq gc-cons-threshold my/original-gc-cons-threshold)))

(add-to-list 'load-path (locate-user-emacs-file "lisp/"))

;; All startup/shutdown performance workarounds live in one place, and must be
;; in effect before package.el evaluates the packages' autoloads.
(require 'init-perf)

;; Package manager: the built-in package.el, with use-package and package-vc.
;;
;; elpaca (2024-04 to 2026-11) is gone because Emacs 31 covers what it was for:
;; use-package and `:vc' are built in, and package.el resolves dependencies on
;; its own.  What elpaca cost: its queues ran after init on
;; every start, evaluating each package's autoloads and use-package body as
;; interpreted code (~150 ms of its own, plus a recursive walk of big checkouts,
;; see the history of init-perf.el), and its recipe menus were state that could
;; go stale ("Unable to determine recipe URL").
;;
;; With `package-quickstart', startup reads one precompiled file of every
;; package's autoloads (var/package-quickstart.el) instead of each package's
;; own; package.el rewrites it after every install, upgrade and delete.  If it
;; is ever stale, `M-x package-quickstart-refresh'.
;;
;; Packages activate between this file and the first frame, i.e. before init.el,
;; so `use-package' bodies in init run synchronously with every package already
;; on `load-path'.  That is why the theme moved from here to init-ui.el: nothing
;; is activated yet at this point, and auto-dark needs the frame's appearance.
;;
;; The archives must stay reachable only for installs and upgrades; nothing
;; here touches the network at startup.  A host where they are blocked
;; overrides `package-archives' in early-init-work.el above.
(setq package-user-dir             (locate-user-emacs-file "elpa/")
      package-quickstart-file      (locate-user-emacs-file "var/package-quickstart.el")
      package-quickstart           t
      load-prefer-newer            t
      use-package-verbose          nil
      use-package-always-ensure    t
      use-package-always-defer     t
      use-package-enable-imenu-support t)
(with-eval-after-load 'package
  (unless (assoc "melpa" package-archives)
    (add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t)))

;; Customizations load here, before anything can install a package: an install
;; saves `package-selected-packages' through Custom, and Custom rewrites the
;; whole of `custom-file' from what it has loaded, so saving into a custom.el
;; that was not loaded yet drops every other setting in it.  (It used to load
;; from no-littering's :config, which under elpaca ran only after the queues.)
(setq custom-safe-themes t)             ; to be overwitten by custom.el
(setq custom-file (locate-user-emacs-file "lisp/custom.el"))
(load custom-file :noerror :nomessage)

;; UI settings before initial frame is created
(setq initial-frame-alist               ; frame size and position
      (or (ignore-errors
            (with-temp-buffer
              (insert-file-contents (locate-user-emacs-file "var/frame-geometry.el"))
              ;; drop nil-valued params (e.g. a file saved from a
              ;; terminal frame, which has no left/top/fullscreen) so
              ;; they can't be applied as bogus GUI frame geometry
              (seq-filter #'cdr (read (current-buffer)))))
          '((width . 130) (height . 50))))
(setq default-frame-alist
      '((tool-bar-lines . 0)            ; speedups
        (vertical-scroll-bars)
        (ns-transparent-titlebar . t)   ; macOS: dark titlebar
        (ns-appearance . dark)
        ;; (font . "Iosevka-14")))         ; font
        (font . "Ubuntu Mono-15")))         ; font
