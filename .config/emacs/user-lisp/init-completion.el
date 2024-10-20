;; -*- lexical-binding: t; -*-

;; Ignore case when completing
(setopt completion-ignore-case t)
(setopt read-file-name-completion-ignore-case t)
(setopt read-buffer-completion-ignore-case t)

;; Modernize completion
(setopt completion-auto-help nil)
(setopt confirm-nonexistent-file-or-buffer t)
(setopt icomplete-scroll t)
(setopt icomplete-show-matches-on-no-input t)
(icomplete-vertical-mode)

;; Show completion popup in GUI
(setopt corfu-auto t)
(setopt corfu-quit-no-match t)
(global-corfu-mode)

(provide 'init-completion)
