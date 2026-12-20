.PHONY: lint

lint:
	shellcheck install.sh \
				.config/i3blocks/scripts/battery \
				.bashrc
