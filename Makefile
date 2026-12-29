# The World - everything, that is done from the command line.
#
#   make                    shows all targets
#   make build              compiles the game and its tests
#   make test               runs all tests, no window is needed
#   make test TEST=hunger   runs a single one
#   make appimage           builds the packages for Linux
#   make window             builds the package for Windows
#   make release            does everything for a new version
#
# Needed for all of them: SBCL with Quicklisp, and cl-raylib, where Quicklisp finds it (f.e.
# a link in ~/quicklisp/local-projects/), with raylib and libffi.
# In addition:
#   appimage, test-appimage   Docker
#   window, test-window       Wine, 7z, curl and xvfb-run
#   docs                      Emacs
#   release                   all of them but Emacs
#
# The packages are written to delivery/out/. Their version is the one in the-world.asd. How
# they are built is explained in documentation.org, "Delivering the game".

# Another Lisp can be used like this: make test SBCL=/opt/sbcl/bin/sbcl
SBCL ?= sbcl

# The test to run, all without it. The names are the ones after DEFINE-TEST in tests/.
TEST ?=

# Where "make install" puts the game. For all users: sudo make install PREFIX=/usr/local
PREFIX ?= $(HOME)/.local

# The version of the game, as it is in the names of the packages.
VERSION := $(shell sed -n 's/^ *:version "\(.*\)".*/\1/p' the-world.asd | head -1)
APPIMAGE = delivery/out/the-world-$(VERSION)-linux-x86_64.AppImage

# Stops at the first error with a backtrace, instead of waiting in the debugger.
LISP = $(SBCL) --noinform --non-interactive

# ASDF looks into this directory first. Otherwise it would take the game Quicklisp knows, even
# if this is another copy of it. The colon at the end stands for the usual places.
export CL_SOURCE_REGISTRY = $(CURDIR):$(CURDIR)/file-browser:

# The libraries of the game and of the tests.
LOAD = --eval "(ql:quickload '(:cl-raylib :cffi :usocket :bordeaux-threads :parachute) :silent t)"

# None of the targets is a file. So they are always done, also if there is one of this name.
.PHONY: help build check test run repl docs todo screenshots appimage window windows test-appimage \
        test-window test-packages release install clean distclean

# The first target is the default one. It collects the texts after the two # below.
help: ## show this list
	@echo "Targets:"
	@sed -n 's/^\([a-z-]*\):.*## \(.*\)/  \1|\2/p' $(MAKEFILE_LIST) \
	    | awk -F'|' '{ printf "%-16s %s\n", $$1, $$2 }'

#### Developing

# ASDF only compiles, what has changed. The results are in ~/.cache/common-lisp/, not here.
build: ## compile all code: the game, the file browser and the tests
	$(LISP) $(LOAD) --eval '(asdf:load-system :the-world/tests)'

# Unlike "build", it compiles everything again, so no warning is overlooked.
check: ## compile all code again and fail, if there is any warning
	$(LISP) $(LOAD) --load delivery/check.lisp

# Only failures and a summary are shown. If one has failed, make fails as well.
test: ## run all tests, or a single one with TEST=name
	$(LISP) $(LOAD) \
	    --eval '(let ((*standard-output* (make-broadcast-stream))) (asdf:load-system :the-world/tests))' \
	    --eval "(let ((report (parachute:test '$(if $(TEST),the-world-tests::$(TEST),(:file-browser-tests :the-world-tests)) :report 'parachute:summary))) (uiop:quit (if (eq (parachute:status report) :passed) 0 1)))"

run: ## start the game from the sources
	$(LISP) $(LOAD) --eval '(asdf:load-system :the-world)' --eval '(the-world::the-world)'

# To play there: (the-world). To leave it: (quit)
repl: ## start Lisp with the game and its tests loaded
	$(SBCL) --noinform $(LOAD) --eval '(asdf:load-system :the-world/tests)' \
	    --eval '(in-package :the-world)'

# The file is also checked for mistakes in its syntax.
docs: ## make delivery/out/documentation.html
	mkdir -p delivery/out
	emacs -Q --batch documentation.org \
	    --eval "(progn (require 'org-lint) (require 'ox-html))" \
	    --eval "(let ((found (org-lint))) (when found (message \"%S\" found) (kill-emacs 1)))" \
	    --eval "(setq org-html-htmlize-output-type nil)" \
	    --eval "(org-export-to-file 'html \"$(CURDIR)/delivery/out/documentation.html\")"

todo: ## show the open tasks in further-tasks.org
	@grep -nE '^\*+ (TODO|SUGGESTED) ' further-tasks.org || echo "Nothing to do"

# The battle is staged in delivery/screenshots.lisp. With TRIES=1, it is taken several times.
screenshots: ## make the pictures for README.md again (needs xvfb-run)
	xvfb-run -a -s "-screen 0 1700x1100x24" \
	    $(LISP) --load delivery/screenshots.lisp

#### Delivering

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

# These only try the packages, that are there, so build them before.
test-appimage: ## start the packages for Linux on other distributions
	delivery/test-linux.sh

test-window: ## start the package for Windows in another Wine
	delivery/test-windows.sh

# Copies of a game must stay the same on all systems. The self-test prints the checksum of one.
test-packages: test-appimage test-window ## do both of them, and compare their games
	@test "$$(grep -h '^Checksum of a game' delivery/out/test/*.log | tr -d '\r' | sort -u | wc -l)" = 1 \
	    && echo "fine    the same game everywhere" \
	    || { echo "FAILED  the games are different:"; \
	         grep '^Checksum of a game' delivery/out/test/*.log; exit 1; }

# One after the other, as each step only makes sense, if the one before was fine.
release: ## check, test, build and try all packages, write their checksums
	@test -z "$$(git status --porcelain)" \
	    || echo "Attention: there are changes, that aren't committed."
	$(MAKE) check
	$(MAKE) test
	$(MAKE) -j2 appimage window
	$(MAKE) test-packages
	cd delivery/out && sha256sum the-world-$(VERSION)-* > SHA256SUMS
	@echo; echo "Version $(VERSION) is ready in delivery/out/:"; cat delivery/out/SHA256SUMS

# The game appears in the menu of the desktop. Needs "make appimage" before. To get rid of it,
# delete the three files, that are named here.
install: ## install the AppImage for the current user, or in PREFIX
	@test -f $(APPIMAGE) || { echo "Please do \"make appimage\" before."; exit 1; }
	install -D -m 755 $(APPIMAGE) "$(PREFIX)/bin/the-world"
	install -D -m 644 delivery/icon.png \
	    "$(PREFIX)/share/icons/hicolor/256x256/apps/the-world.png"
	mkdir -p "$(PREFIX)/share/applications"
	printf '%s\n' '[Desktop Entry]' Type=Application 'Name=The World' \
	    'Comment=A strategy game' 'Exec="$(PREFIX)/bin/the-world"' Icon=the-world \
	    'Categories=Game;StrategyGame;' \
	    > "$(PREFIX)/share/applications/the-world.desktop"

#### Cleaning

# What was downloaded and Wine stay, so building again is fast.
clean: ## delete the packages and everything left from building them
	rm -rf delivery/out/linux delivery/out/windows delivery/out/test
	rm -f delivery/out/the-world-* delivery/out/SHA256SUMS delivery/out/documentation.html

distclean: clean ## delete the downloaded tools for Windows, too
	rm -rf delivery/out
