;;; init-ext.el --- External integrations  -*- lexical-binding: t; -*-

(setopt dired-mouse-drag-files t)

(use-package dired-hide-dotfiles
  :general (:keymaps 'dired-mode-map "." 'dired-hide-dotfiles-mode))
(use-package dired-gitignore
  :hook (dired-load . dired-gitignore-global-mode)
  :general (:keymaps 'dired-mode-map "M-." 'dired-gitignore-global-mode))

(use-package xclip :hook elpaca-after-init) ; {clipboard,mouse} in terminal Emacs
(add-hook 'elpaca-after-init-hook #'xterm-mouse-mode)

(use-package ghostel
  :custom
  ;; Fetch the prebuilt native module without the first-use prompt; the
  ;; alternative is building it from source, which needs a pinned zig.
  (ghostel-module-auto-install 'download)
  ;; Keep the module outside elpaca's build tree: a rebuild there deletes the
  ;; file while Emacs still has it loaded.
  (ghostel-module-directory (no-littering-expand-var-file-name "ghostel/"))
  :general ("<f5>" 'rlr/ghostel-toggle)
  :config
  ;; Semi-char mode forwards function keys to the program running in the
  ;; terminal; listing F5 here lets the global binding work inside it too.
  ;; This extends the default list rather than restating it, and runs after
  ;; load because the option's setter rebuilds the keymap with a function the
  ;; package only defines then.
  (setopt ghostel-keymap-exceptions
          (cl-adjoin "<f5>" ghostel-keymap-exceptions :test #'equal)))

(use-package man :ensure nil
  :custom
  (Man-width-max nil)
  (Man-notify-method 'aggressive)
  :general (:keymaps 'Man-mode-map "/" 'isearch-forward-word))

(use-package google-this :hook (perf/idle . google-this-mode)) ; see init-perf.el

;; Edit browser textareas in Emacs.  The server has to start from a hook: with
;; `use-package-always-defer' nothing loads the package, so a `:config' form
;; calling it would never run.  `perf/idle': see init-perf.el.
(use-package atomic-chrome :hook (perf/idle . atomic-chrome-start-server))


(provide 'init-ext)
