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
;; in effect before elpaca processes its first queue.
(require 'init-perf)

;; package manager: Elpaca (https://github.com/progfolio/elpaca)
(setq load-prefer-newer                t
      package-enable-at-startup        nil
      use-package-verbose              nil
      use-package-always-ensure        t
      use-package-always-defer         t
      use-package-enable-imenu-support t)
(load "init-elpaca.el" nil :nomessage)
(elpaca elpaca-use-package (elpaca-use-package-mode))

(use-package auto-compile
  :disabled                             ; hmm
  :custom (auto-compile-display-buffer nil)
  :init
  (auto-compile-on-load-mode)
  (auto-compile-on-save-mode))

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
(setq custom-safe-themes t)             ; to be overwitten by custom.el
(use-package batppuccin
  :init (load-theme 'batppuccin-frappe :no-confirm))
(use-package auto-dark
  :custom (auto-dark-themes '((batppuccin-mocha) (batppuccin-frappe)))
  ;; needs a GUI to poll the appearance; errors out in the batch Emacs that
  ;; .local/bin/elpaca_update.py runs
  :init (unless noninteractive (auto-dark-mode)))
