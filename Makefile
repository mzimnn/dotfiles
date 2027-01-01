.PHONY: lint shellcheck

lint: shellcheck

shellcheck:
	shellcheck install.sh \
				.config/bash/aliases \
				.config/bash/prompt \
				.config/i3blocks/scripts/battery \
				.bashrc
