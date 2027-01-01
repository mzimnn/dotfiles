;; -*- lexical-binding: t; -*-

;; Set up package.el and install packages
(require 'init-package)

;; Enable tree-sitter modes
(setopt treesit-auto-install-grammar 'always)
(setopt treesit-enabled-modes '(rust-ts-mode typescript-ts-mode yaml-ts-mode))

;; Load own modes
(require 'focus-mode)

;; Load utility functions
(require 'init-utils)

;; Load separate init files
(require 'init-calendar)
(require 'init-completion)
(require 'init-dired)
(require 'init-editing)
(require 'init-evil)
(require 'init-eww)
(require 'init-git)
(require 'init-misc)
(require 'init-org)
(require 'init-term)
(require 'init-visual)

;; Load key bindings
(require 'init-keys)

;; Load machine-specific configurations if available
(require 'init-local nil t)

;; Move customization settings into own file but do NOT load them
(setopt custom-file (expand-file-name "custom.el" user-emacs-directory))
