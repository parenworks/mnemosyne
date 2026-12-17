.PHONY: run preview test smoke
run:
	@bin/mnemo
preview:
	@bin/mnemo preview
test:
	@bin/mnemo test
smoke:
	@python3 tests/terminal.py
