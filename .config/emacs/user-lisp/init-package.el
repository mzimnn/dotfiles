;; -*- lexical-binding: t; -*-

;; Set up package.el to work with MELPA
(require 'package)
(add-to-list 'package-archives
             '("melpa" . "https://melpa.org/packages/"))
(add-to-list 'package-unsigned-archives "melpa")
(setopt package-archive-priorities
        '(("gnu" . 20)
          ("nongnu" . 10)
          ("melpa" . 0)))

;; Install packages
(setopt package-check-signature t)
;; See: https://github.com/emacs-evil/evil/issues/1983
(setopt package-pinned-packages '((evil . "melpa")))
(setopt package-selected-packages
        '( corfu csv-mode dictcc diff-hl dtrt-indent evil evil-surround
           hl-todo ledger-mode magit markdown-mode olivetti org-roam ))

(unless (seq-every-p #'package-installed-p package-selected-packages)
  (package-refresh-contents)
  (package-install-selected-packages t))

(provide 'init-package)
