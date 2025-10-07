# Common setup for loading dependencies
LOAD_DEPS = (progn (asdf:load-asd (truename \"../cl-sexp-parser.asd\")) (asdf:load-asd (truename \"asd-analyzer.asd\")))
LOAD_TESTS = $(LOAD_DEPS) (ql:quickload :asd-analyzer/tests)
LOAD_TESTS_SILENT = $(LOAD_DEPS) (ql:quickload :asd-analyzer/tests :silent t)

test:
	@ros run \
		-e "$(LOAD_DEPS) (asdf:test-system :asd-analyzer)" \
		-q

test-all: asd
	@rm -f defpackage-mismatch.log defpackage-missing.log
	@ros run \
		-e "$(LOAD_TESTS_SILENT)" \
		-e "(asd-analyzer.parser-runner:test-parser-all)" \
		-q

test-single:
	@ros run \
		-e "$(LOAD_TESTS_SILENT)" \
		-e "(asd-analyzer.parser-runner:test-parser)" \
		-q
# system
system:
	@ros run \
		-e "$(LOAD_TESTS_SILENT)" \
		-e "(asd-analyzer.output-systems:output-systems-txt-all)" \
		-q

# parse-components - parse component files using cl-sexp-parser
parse-components:
	@ros dynamic-space-size=4096 run \
		-e "$(LOAD_TESTS_SILENT)" \
		-e "(asd-analyzer.parse-components:parse-components-all)" \
		-q

# debug-components - debug component structures
debug-components:
	ros run \
		-e "$(LOAD_TESTS_SILENT)" \
		-e "(asd-analyzer.parse-components:debug-component-structures)" \
		-q

# Dataset operations using test system
download:
	@ros run \
		-e "$(LOAD_TESTS)" \
		-e "(asd-analyzer.tests::download)" \
		-q

extract:
	@echo "Extracting tgz files..."
	@cd downloads && for f in *.tgz; do tar -xzf "$$f" 2>/dev/null || echo "Failed to extract $$f"; done
	@echo "Extraction completed."

asd:
	@echo "Building ASD file list..."
	@find downloads -name "*.asd" > asd
	@echo "Created asd file with $$(wc -l < asd) ASD files."

setup: download extract asd
	@echo "Setup completed. Ready for analysis."
clean:
	@rm -f asd list

.PHONY: test test-single test-all all-asd analyze load download extract setup clean parse-components debug-components
