# The World - everything, that is done from the command line.
#
#   make            shows all targets
#   make build      compiles the game and its tests
#   make test       runs all tests, no window is needed
#   make run        starts the game from the sources
#   make appimage   builds the packages for Linux
#   make window     builds the package for Windows
#
# Needed for all of them: SBCL with Quicklisp, and cl-raylib, where Quicklisp finds it (f.e.
# a link in ~/quicklisp/local-projects/), with raylib and libffi.
# In addition for "appimage" and "test-packages": Docker.
# In addition for "window": Wine, 7z and curl.
#
# The packages are written to delivery/out/. Their version is the one in the-world.asd. How
# they are built is explained in documentation.org, "Delivering the game".

# Another Lisp can be used like this: make test SBCL=/opt/sbcl/bin/sbcl
SBCL ?= sbcl

# Stops at the first error with a backtrace, instead of waiting in the debugger.
LISP = $(SBCL) --noinform --non-interactive

# ASDF looks into this directory first. Otherwise it would take the game Quicklisp knows, even
# if this is another copy of it. The colon at the end stands for the usual places.
export CL_SOURCE_REGISTRY = $(CURDIR):$(CURDIR)/file-browser:

# The libraries of the game and of the tests.
LOAD = --eval "(ql:quickload '(:cl-raylib :cffi :parachute) :silent t)"

# None of the targets is a file. So they are always done, also if there is one of this name.
.PHONY: help build test run appimage window windows test-packages clean distclean

# The first target is the default one. It collects the texts after the two # below.
help: ## show this list
	@echo "Targets:"
	@sed -n 's/^\([a-z-]*\):.*## \(.*\)/  \1|\2/p' $(MAKEFILE_LIST) \
	    | awk -F'|' '{ printf "%-16s %s\n", $$1, $$2 }'

# ASDF only compiles, what has changed. The results are in ~/.cache/common-lisp/, not here.
build: ## compile all code: the game, the file browser and the tests
	$(LISP) $(LOAD) --eval '(asdf:load-system :the-world/tests)'

# Only failures and a summary are shown. If one has failed, make fails as well. A single test
# can be run in the REPL: (parachute:test 'the-world-tests::hunger)
test: ## run all tests of the game and of the file browser
	$(LISP) $(LOAD) \
	    --eval '(let ((*standard-output* (make-broadcast-stream))) (asdf:load-system :the-world/tests))' \
	    --eval "(let ((report (parachute:test '(:file-browser-tests :the-world-tests) :report 'parachute:summary))) (uiop:quit (if (eq (parachute:status report) :passed) 0 1)))"

run: ## start the game from the sources
	$(LISP) $(LOAD) --eval '(asdf:load-system :the-world)' --eval '(the-world::the-world)'

# The script makes both packages from the same directory. The first time takes some minutes,
# as SBCL and raylib are built in a container with an old Debian.
appimage: ## build the AppImage for Linux, and a tar.gz with the same content
	delivery/linux.sh

# SBCL for Windows runs in a Wine of its own, ~/.wine isn't used. The first time downloads
# about 90 MB.
window: ## build the zip for Windows
	delivery/windows.sh

# The same, for everybody who types it like this.
windows: window

# Doesn't build anything, so do "make appimage" before.
test-packages: ## start the packages for Linux on other distributions
	delivery/test-linux.sh

# What was downloaded and Wine stay, so building again is fast.
clean: ## delete the packages and everything left from building them
	rm -rf delivery/out/linux delivery/out/windows delivery/out/test
	rm -f delivery/out/the-world-*

distclean: clean ## delete the downloaded tools for Windows, too
	rm -rf delivery/out
