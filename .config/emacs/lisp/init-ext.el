;;; init-ext.el --- External integrations  -*- lexical-binding: t; -*-

(setopt dired-mouse-drag-files t)

(use-package dired-hide-dotfiles
  :general (:keymaps 'dired-mode-map "." 'dired-hide-dotfiles-mode))
(use-package dired-gitignore
  :hook (dired-load . dired-gitignore-global-mode)
  :general (:keymaps 'dired-mode-map "M-." 'dired-gitignore-global-mode))

(use-package xclip :hook elpaca-after-init) ; {clipboard,mouse} in terminal Emacs
(add-hook 'elpaca-after-init-hook #'xterm-mouse-mode)

(defun my/ghostel-toggle ()
  "Hide the ghostel window you are in, or show a terminal in a bottom drawer."
  (interactive)
  (if (derived-mode-p 'ghostel-mode)
      (quit-window)
    ;; `ghostel' displays its buffer with a same-window action of its own; the
    ;; overriding action is consulted first, so it can redirect that to a split.
    ;; Reuse comes first so a terminal that is already visible isn't duplicated.
    (let ((display-buffer-overriding-action
           '((display-buffer-reuse-window display-buffer-in-direction)
             (direction . bottom)
             (window-height . 0.3))))
      (ghostel))))

(use-package ghostel
  :custom
  ;; Fetch the prebuilt native module without the first-use prompt; the
  ;; alternative is building it from source, which needs a pinned zig.
  (ghostel-module-auto-install 'download)
  ;; Keep the module outside elpaca's build tree: a rebuild there deletes the
  ;; file while Emacs still has it loaded.
  (ghostel-module-directory (no-littering-expand-var-file-name "ghostel/"))
  :general ("<f5>" 'my/ghostel-toggle)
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

(use-package google-this :hook elpaca-after-init)

;; Edit browser textareas in Emacs.  The server has to start from a hook: with
;; `use-package-always-defer' nothing loads the package, so a `:config' form
;; calling it would never run.
(use-package atomic-chrome :hook (elpaca-after-init . atomic-chrome-start-server))


(provide 'init-ext)
