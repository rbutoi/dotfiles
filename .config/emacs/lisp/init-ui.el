;;; init-ui.el --- UI / UX  -*- lexical-binding: t; -*-

(use-package general :demand t)        ; keybinds

;; Theme.  Lived in early-init.el under elpaca, where it only queued: the theme
;; loaded after init anyway.  package.el activates packages after early-init.el,
;; so here is the first point where batppuccin is on `load-path'; auto-dark must
;; come after the first frame too, which is created before init.el, because the
;; workaround in init-perf.el reads `ns-system-appearance' from it.
(use-package batppuccin
  :init (load-theme 'batppuccin-frappe :no-confirm))
(use-package auto-dark
  :custom (auto-dark-themes '((batppuccin-mocha) (batppuccin-frappe)))
  ;; needs a GUI to poll the appearance; errors out in the batch Emacs that
  ;; .local/bin/emacs_package_update.py runs
  ;; Its first switch loads batppuccin-mocha without :no-confirm.  Under elpaca
  ;; that ran from the queue while early-init.el's `custom-safe-themes' t was
  ;; still in effect, before custom.el's list (which has neither batppuccin
  ;; hash) replaced it; custom.el now loads first, so allow it here the same
  ;; way.  Later switches, at runtime, go by the list as before.
  :init (unless noninteractive
          (let ((custom-safe-themes t))
            (auto-dark-mode))))

(context-menu-mode)
(global-hl-line-mode)
(column-number-mode)
(global-goto-address-mode)
(general-add-hook '(prog-mode-hook text-mode-hook)
                  'display-line-numbers-mode)

(setopt inhibit-startup-screen  t
        initial-scratch-message "")

(general-def
  "C-x C-m"   'execute-extended-command ; more convenient than M-x
  "C-x m"     'consult-mode-command
  "s-m"       'suspend-frame
  "C-x M-c"   (cmd! (message "restarting...") (restart-emacs))
  "C-x C-M-c" 'save-buffers-kill-emacs
  "C-s-f"     'toggle-frame-fullscreen)

(use-package persistent-geometry :ensure ; save window geometry across restarts
  nil :hook (kill-emacs . persistent-geometry-save))
(use-package minions                    ; hiding list of minor modes in modeline
  :hook after-init)
(use-package solaire-mode               ; differentiate background of non-file buffers
  :hook (after-init . solaire-global-mode))
(use-package ultra-scroll               ; pixel-smooth scrolling
  :hook after-init) 
(use-package zoom-window                ; temporarily show one window
  :general ("C-x C-z" 'zoom-window-zoom)) 
(use-package transient-posframe         ; popups in middle of emacs
	:disabled															; how to handle terminal frames?
  :hook after-init)

(use-package which-key                  ; show available keybinds after a prefix
  :hook after-init
  :general ("C-h M-m" 'which-key-show-major-mode))
(use-package which-key-posframe         ; ... as a popup
  :hook (which-key-mode . which-key-posframe-mode))

(use-package helpful                    ; improved help windows
  :general
  ([remap describe-command]  'helpful-command)
  ([remap describe-function] 'helpful-callable)
  ([remap describe-key]      'helpful-key)
  ([remap describe-symbol]   'helpful-symbol)
  ([remap describe-variable] 'helpful-variable))

(use-package popper                     ; make ephemeral windows [...]
  :hook (after-init
         (popper-mode . popper-echo-mode))  
  :general ("M-`"   'popper-toggle
            "M-~"   'popper-toggle-type)
  :config
  (setq-union popper-reference-buffers
              '("\\*.*Shell Command.*\\*"
                help-mode
                helpful-mode)))


(provide 'init-ui)
