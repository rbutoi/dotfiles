;;; init-emacs.el --- Better defaults  -*- lexical-binding: t; -*-

(use-package server :ensure nil :demand t ; for emacsclient
  ;; not from a batch Emacs (.local/bin/elpaca_update.py): it would claim the
  ;; socket for as long as it runs whenever the interactive Emacs isn't up
  :config (unless (or noninteractive (server-running-p)) (server-start)))

(use-package no-littering ;; :demand t
					; clean up emacs config dir
  :init (setopt no-littering-etc-directory (file-name-concat user-emacs-directory "lisp/"))
  :custom
  (create-lockfiles nil)
  (elpaca-lock-file (no-littering-expand-etc-file-name "elpaca-lock.el"))
  :config
  (no-littering-theme-backups)
  (setopt custom-file (no-littering-expand-etc-file-name "custom.el"))
  (load custom-file nil :nomessage))

(use-package system-packages)           ; installing system packages from Emacs

(setopt confirm-kill-processes nil
        use-short-answers t)
(when (eq system-type 'darwin)
  (setopt mac-option-modifier       'meta
          mac-command-modifier      'super
          insert-directory-program  "gls" ; gnu coreutils
          manual-program            "gman"))

;; Emacs started from the Dock/launchd inherits only /usr/bin:/bin:/usr/sbin:/sbin, so
;; magit-delta failed with "Searching for program: No such file or directory, delta"
;; (rg, gls etc. were equally invisible). exec-path-from-shell (commented out below) would
;; fix it by spawning a fish at startup, which costs real time; the dirs are fixed and
;; known, so add them directly. mise's shims, not its install dirs: they survive version
;; bumps, and run through /opt/homebrew/bin/mise.
(when (eq system-type 'darwin)
  (dolist (dir (reverse (list "/opt/homebrew/bin" "/opt/homebrew/sbin"
                              (expand-file-name "~/.local/bin")
                              (expand-file-name "~/.local/share/mise/shims"))))
    (when (file-directory-p dir)
      (add-to-list 'exec-path dir)
      (setenv "PATH" (concat dir ":" (getenv "PATH"))))))

(when use-package-verbose
  (add-hook 'emacs-startup-hook
            (lambda ()
              (message "Emacs ready in %s with %d garbage collections."
                       (format "%.2f seconds"
                               (float-time (time-subtract after-init-time before-init-time)))
                       gcs-done))))

;; (use-package exec-path-from-shell
;;   :disabled                             ; hmm
;;   :config
;;   (dolist (var '("RIPGREP_CONFIG_PATH"))
;;     (add-to-list 'exec-path-from-shell-variables var))
;;   (exec-path-from-shell-initialize))


(provide 'init-emacs)
