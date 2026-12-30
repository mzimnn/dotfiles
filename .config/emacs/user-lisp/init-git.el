;; -*- lexical-binding: t; -*-

;; Ensure Magit can be accessed via project.el
(require 'magit-extras)

;; Highlight too long commit summary
(setopt git-commit-summary-max-length 50)

;; Do not collapse inline diff while editing commit messages
(delete #'git-commit-collapse-diff git-commit-setup-hook)
;; Do not support ChangeLog entries to avoid problems with `fill-paragraph'
(delete #'git-commit-setup-changelog-support git-commit-setup-hook)

(defun mz/configure-git-commit-mode ()
  "Configure `git-commit-mode'."
  ;; Specify when to wrap lines
  (setq-local fill-column 72)
  ;; Enable spellchecker
  (when (mz/ispell-program-installed-p)
    (flyspell-mode)))

(add-hook 'git-commit-mode-hook #'mz/configure-git-commit-mode)

;; Don't show relevant diff when committing
(setopt magit-commit-show-diff nil)
;; Highlight differences within a line
(setopt magit-diff-refine-hunk 'all)
;; Highlight whitespace changes
(setopt magit-diff-refine-ignore-whitespace nil)
;; Specify which format `magit-pop-revision-stack' should use
(setopt magit-pop-revision-stack-format '("reference"))
;; Don't ask when saving buffers automatically
(setopt magit-save-repository-buffers 'dontask)
(setopt vc-suppress-confirm t)

;; Follow version-controlled symbolic links without asking
(setopt vc-follow-symlinks t)

;; Do not draw borders around fringe indicators
(setopt diff-hl-draw-borders nil)
;; Highlight uncommitted changes
;; TODO: Enable diff-hl-margin-mode if Emacs runs in the terminal. It's not easy
;; though to check that. For example it is not possible to just call
;; display-graphic-p here, since Emacs can also be started as a daemon. In that
;; case this function would always return nil.
;; See: https://emacsredux.com/blog/2022/06/03/detecting-whether-emacs-is-running-in-terminal-or-gui-mode/
(setopt diff-hl-show-staged-changes nil)
(global-diff-hl-mode)
(diff-hl-flydiff-mode)
(add-hook 'magit-pre-refresh-hook #'diff-hl-magit-pre-refresh)
(add-hook 'magit-post-refresh-hook #'diff-hl-magit-post-refresh)

;; Auto-generate an instant commit message
(defun mz/retrieve-git-status-lines ()
  "Parse the output of `git status --porcelain' into a list."
  (mapcar (lambda (status-line)
            (list (substring status-line 0 2)
                  (substring status-line 3)))
          (magit-git-lines "status" "--porcelain")))

(defun mz/keep-staged-status-lines (status-lines)
  "Only keep STATUS-LINES which are staged."
  (seq-filter (lambda (status-line)
                ;; See git-status(1) for more information about the status codes
                (seq-contains-p '("M" "T" "A" "D" "R" "C")
                                (substring (car status-line) 0 1)))
              status-lines))

(defun mz/get-paths-from-status-lines (status-lines)
  "Retrieve the paths of the STATUS-LINES."
  (mapcan (lambda (status-line)
            (cdr status-line))
          status-lines))

(defun mz/convert-to-instant-commit-msg (filenames)
  "Convert FILENAMES into an instant commit message."
  (if (length= filenames 0)
      nil
    (concat "Changes in "
            (cond ((length= filenames 1)
                   (car filenames))
                  (t
                   (concat
                    (mapconcat #'identity (butlast filenames) ", ")
                    " and " (car (last filenames))))))))

(defun mz/git-instant-commit-msg ()
  "Return instant commit message for current Git repository."
  (mz/convert-to-instant-commit-msg
   (mz/sort-alphabetically
    (mapcar #'file-name-nondirectory
            (mz/get-paths-from-status-lines
             (mz/keep-staged-status-lines
              (mz/retrieve-git-status-lines)))))))

(defun mz/git-instant-commit ()
  "Commit staged changes with an instant commit message."
  (interactive)
  ;; `magit-commit-assert' checks if there are any staged changes, if not it
  ;; prompts the user if he/she wants to stage all unstaged changes. The
  ;; function `magit-commit-create' also invokes this assertion but this has to
  ;; be done before the commit message is generated. Only then all staged files
  ;; are included in the commit message.
  (when (setq args (magit-commit-assert nil))
    (when (member "--all" args)
      (magit-run-git "add" "-u"))
    (magit-commit-create `("-m" ,(mz/git-instant-commit-msg)))))

(add-hook 'magit-mode-hook
          (lambda ()
            (transient-append-suffix 'magit-commit "c"
              '("C" "Instant commit" mz/git-instant-commit))))

(provide 'init-git)
