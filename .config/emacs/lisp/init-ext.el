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
  :general ("<f5>" 'ghostel)
  :config
  ;; Keep the module outside elpaca's build tree: a rebuild there deletes the
  ;; file while Emacs still has it loaded.
  (setopt ghostel-module-directory (no-littering-expand-var-file-name "ghostel/"))
  ;; Semi-char mode forwards function keys to the program running in the
  ;; terminal; listing F5 here lets the global binding work inside it too.
  ;; The option's setter rebuilds the keymap, so it has to go through setopt.
  (setopt ghostel-keymap-exceptions
          (cl-adjoin "<f5>" ghostel-keymap-exceptions :test #'equal)))

(use-package man :ensure nil
  :custom
  (Man-width-max nil)
  (Man-notify-method 'aggressive)
  :general (:keymaps 'Man-mode-map "/" 'isearch-forward-word))

(use-package google-this :hook elpaca-after-init)

(use-package atomic-chrome :config (atomic-chrome-start-server)) ; edit browser textareas in Emacs


(provide 'init-ext)
