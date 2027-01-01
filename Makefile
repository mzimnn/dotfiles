.PHONY: emacs-check-declare emacs-compile emacs-install-packages lint shellcheck

elisp_files := $(shell find . -type f -name '*.el' \
					-not -name 'init.el' \
					-not -name 'init-eww.el' \
					-not -name 'init-git.el' \
					-not -name 'init-keys.el' \
					-not -name 'init-misc.el' \
					-not -name 'init-utils.el' \
					-not -name 'init-visual.el')

lint: emacs-check-declare emacs-compile shellcheck

emacs-install-packages:
	emacs -Q --batch --script .config/emacs/user-lisp/init-package.el

emacs-check-declare: emacs-install-packages
	emacs -Q --batch \
		-f package-initialize \
		--eval '(when (check-declare-directory ".config/emacs/") (kill-emacs 1))'

emacs-compile: emacs-install-packages
	emacs -Q --batch \
		-f package-initialize \
		--eval '(setopt byte-compile-error-on-warn t)' \
		-f batch-byte-compile $(elisp_files)

shellcheck:
	shellcheck install.sh \
				.config/bash/aliases \
				.config/bash/prompt \
				.config/i3blocks/scripts/battery \
				.bashrc
