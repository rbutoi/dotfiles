;;; init.el --- Emacs config  -*- lexical-binding: t; -*-

(require 'init-perf)                    ; first: workarounds that must precede the packages
(require 'init-emacs)
(require 'init-fns)
(require 'init-ui)

(require 'init-buffers)
(require 'init-completion)
(require 'init-editing)
(require 'init-programming)
(require 'init-eglot)
(require 'init-langs)
(require 'init-vcs)
(require 'init-ext)

(require 'work nil :noerror)
