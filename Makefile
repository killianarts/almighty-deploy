.PHONY: test run

test:
	sbcl --non-interactive --no-sysinit --no-userinit --load scripts/test.lisp

run:
	sbcl --load load-system.lisp --eval '(almighty-deploy:run-deploy-app)'
