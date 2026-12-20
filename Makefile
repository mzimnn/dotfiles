.PHONY: lint

lint:
	shellcheck install.sh \
				.config/bash/aliases \
				.config/i3blocks/scripts/battery \
				.bashrc
