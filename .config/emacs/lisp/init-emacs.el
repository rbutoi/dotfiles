;;; init-emacs.el --- Better defaults  -*- lexical-binding: t; -*-

(use-package server :ensure nil :demand t ; for emacsclient
  ;; not from a batch Emacs (.local/bin/emacs_package_update.py): it would claim the
  ;; socket for as long as it runs whenever the interactive Emacs isn't up
  :config (unless (or noninteractive (server-running-p)) (server-start)))

(use-package no-littering              ; clean up emacs config dir
  ;; Loaded first so every later package finds its state paths under var/.
  ;; (Under elpaca the first `no-littering-expand-*' call loaded it, from the
  ;; queue.)  custom.el is loaded in early-init.el; see there for why.
  :demand t
  :init (setopt no-littering-etc-directory (file-name-concat user-emacs-directory "lisp/"))
  :custom
  (create-lockfiles nil)
  :config
  (no-littering-theme-backups))

(use-package system-packages)           ; installing system packages from Emacs

(setopt confirm-kill-processes nil
        use-short-answers t)
(when (eq system-type 'darwin)
  (setopt mac-option-modifier       'meta
          mac-command-modifier      'super
          insert-directory-program  "gls" ; gnu coreutils
          manual-program            "gman"))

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
