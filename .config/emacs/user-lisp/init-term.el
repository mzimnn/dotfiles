;; -*- lexical-binding: t; -*-

(declare-function project-root "project" (project))
(declare-function term-handle-exit "term" (process-name msg))

(defun mz/ansi-term (&optional arg)
  "Start a terminal-emulator using bash.

If called with a prefix ARG, use a new buffer instead of reusing
the existing term buffer."
  (interactive "p")
  ;; Use first buffer in list
  (let ((buffer (car (match-buffers '(derived-mode . term-mode)))))
    (if (and buffer (not (eq arg 4)))
        (pop-to-buffer buffer)
      ;; In case of a project use its root directory
      (let ((default-directory (if (project-current)
                                   (project-root (project-current))
                                 default-directory)))
        (ansi-term "bash")))))

;; TODO: Generalize this function: It should be a higher order function which
;; excepts just MODES and returns an appropriate function.
(defun mz/derived-term-mode-p (buffer-name _action)
  "Return non-nil if major mode of BUFFER-OR-NAME is derived from `term-mode'.

This function can be used as a condition in
`display-buffer-alist'. The parameter ACTION is ignored."
  (buffer-match-p `(derived-mode . term-mode) buffer-name))

(defun mz/term-handle-exit (_process-name _msg)
  "Kill the current buffer and delete its window.

It can be used to advice `term-handle-exit'."
  (kill-buffer)
  ;; Only delete window if it is not the only one, otherwise `delete-window'
  ;; would fail.
  (unless (one-window-p t)
    (delete-window)))

;; Open term buffer below the selected window
(add-to-list 'display-buffer-alist
             '(mz/derived-term-mode-p (display-buffer-below-selected)))

;; Make URLs and email addresses clickable
(add-hook 'term-mode-hook #'goto-address-mode)

;; Kill term buffer after exit
(advice-add #'term-handle-exit :after #'mz/term-handle-exit)

(provide 'init-term)
