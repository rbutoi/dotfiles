;;; init-eglot.el --- Eglot (LSP)  -*- lexical-binding: t; -*-

(use-package eglot :ensure nil
  :hook ((eglot-managed-mode . (lambda () (eglot-inlay-hints-mode -1))) ; distracting
         ;; `typescript-ts-base-mode' (not "typescript-base-mode", which doesn't exist and made
         ;; this hook a silent no-op) is the parent of both typescript-ts-mode and tsx-ts-mode;
         ;; `js-base-mode' covers js-ts-mode.
         ((fish-mode js-base-mode typescript-ts-base-mode svelte-mode terraform-mode
                     c++-mode go-mode rust-mode clojure-mode cue-mode)
          . eglot-ensure))
  :custom (eglot-autoshutdown t)
  :config
  ;; The Corfu wiki's eglot recipe: the cache buster makes the capf fetch candidates from the
  ;; server again rather than reuse an earlier completion table, which matters for servers
  ;; that return many candidates up front, as typescript-language-server tends to.
  ;; https://github.com/minad/corfu/wiki
  (advice-add 'eglot-completion-at-point :around #'cape-wrap-buster)
  :general
  (:keymaps 'eglot-mode-map
            "C-c r"  'eglot-rename
            "C-c a"  'eglot-code-actions
            "<f7>"   'eglot-momentary-inlay-hints))

;; Needed for monorepos (one git root, a package.json/tsconfig.json and
;; node_modules per package). Eglot's project root is the git root, and typescript-language-server
;; looks for `node_modules/typescript' in that root, finds none and exits ("Could not find a valid
;; TypeScript installation"). This makes eglot treat the nearest package.json/tsconfig.json
;; directory as the project, but only while eglot looks it up (`eglot-lsp-context'), so
;; project.el commands in the same buffers keep the git root. It also prefers the project's own
;; node_modules/.bin tools over PATH. Default server is typescript-language-server. Optional
;; later: `eglot-typescript-preset-rass-tools' (e.g. biome) combines servers through rassumfrassum.
;;
;; Auto-setup is off and setup runs from :config instead: despite its docs ("when eglot loads"),
;; the package's autoloads call setup at once whenever `after-init-time' is set, which under
;; elpaca it always is, so eglot, jsonrpc and flymake loaded on every start (363 ms). The setq
;; has to precede elpaca evaluating the autoloads, which happens after init.el.
;; `:demand t' because with `use-package-always-defer', `:after' alone only waits
;; and never loads the package (the setup used to happen only through the slow
;; auto-setup above).
(setq eglot-typescript-preset-auto-setup nil)
(use-package eglot-typescript-preset
  :after eglot
  :demand t
  :config (eglot-typescript-preset-setup))

(use-package eglot-python-preset
  :disabled
  :defer 1
  :custom (eglot-python-preset-lsp-server 'ty)
  :config (eglot-python-preset-setup))

(use-package eldoc-mouse
  :disabled                             ; TODO: slightly buggy
  :vc (:url "https://github.com/huangfeiyu/eldoc-mouse" :rev :newest)
  :general
  (:keymaps 'eldoc-mouse-mode-map
            "<f1> <f1>" 'eldoc-mouse-pop-doc-at-cursor)
  :hook eldoc-mode)


(provide 'init-eglot)
