test:
	@ros run \
		--eval "(asdf:load-asd (truename \"cl-sexp-parser.asd\"))" \
		--eval "(ql:quickload '(:cl-sexp-parser/tests))" \
		--eval "(uiop:quit (if (rove:run :cl-sexp-parser/tests) 0 1))" \
		--quit

.PHONY: test load
