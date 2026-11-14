;;; init-langs.el --- Programming languages  -*- lexical-binding: t; -*-

;; Web
;; No `typescript-mode' package: Emacs 31's built-in `typescript-ts-mode' (via
;; `typescript-ts-mode-maybe' in `auto-mode-alist') knows the pinned grammar sources and, with
;; `treesit-auto-install-grammar' at its default `ask', offers to build them on first use of a
;; .ts/.tsx file, so there is nothing to preload (treesit-auto was banished for load time, see
;; init-fns.el). Without the grammars the mode silently falls back to the old `typescript-mode',
;; which derives from plain `prog-mode', so no eglot hook for TypeScript ever fired.
(use-package svelte-mode
  :config
  (with-eval-after-load 'eglot
    (add-to-list 'eglot-server-programs '(svelte-mode . ("svelteserver" "--stdio")))))
(use-package json-mode)
(use-package jq-mode)
(use-package csv-mode)
(setopt js-indent-level tab-width)

;; Markup and config
(use-package markdown-mode)
(use-package grip-mode                  ; markdown preview
  :config (setq grip-command 'auto)     ; auto, grip, go-grip or mdopen
  :general (:keymaps 'markdown-mode-command-map
                     "g" 'grip-mode))
(use-package yaml-mode)
(use-package dockerfile-mode)
(use-package terraform-mode)
(use-package i3wm-config-mode)
(use-package nix-mode)
(use-package cue-mode
  :config
  (with-eval-after-load 'eglot
    (add-to-list 'eglot-server-programs '(cue-mode . ("cue" "lsp")))))
(add-to-list 'auto-mode-alist '("CODEOWNERS" . gitignore-mode))

;; Systems programming
(use-package rust-mode)
(use-package go-mode)
(use-package zig-mode)
(use-package swift-mode)

;; Scripting
(use-package lua-mode)
(use-package fish-mode
  :config
  (with-eval-after-load 'eglot
    (add-to-list 'eglot-server-programs
                 '(fish-mode . ("fish-lsp" "start")))))

;; Lisps
(use-package clojure-mode)

;; Build systems
(use-package just-mode)
;; Its main file sits in a subdirectory of CMake's whole repository (261 MB, 36k
;; files), which elpaca otherwise walks on every start to find it (~310 ms).
(use-package cmake-mode :ensure (:main "Auxiliary/cmake-mode.el"))


(provide 'init-langs)
