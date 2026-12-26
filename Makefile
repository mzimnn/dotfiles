.PHONY: lint

lint:
	shellcheck install.sh \
				.config/bash/aliases \
				.config/bash/prompt \
				.config/i3blocks/scripts/battery \
				.bashrc
