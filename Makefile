.PHONY: run preview test unit integration smoke
run:
	@bin/mnemo
preview:
	@bin/mnemo preview
test: unit integration
unit:
	@bin/mnemo test
integration:
	@python3 tests/terminal.py
smoke: integration
