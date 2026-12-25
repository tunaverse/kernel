SCHEME ?= /usr/lib/csv10.4.1/ta6le/scheme
# make install puts scheme in PREFIX/bin, away from the archives the program
# links, which go in PREFIX/lib/csvVERSION/MACHINE.
CHEZ_VERSION := $(shell $(SCHEME) --version 2>&1)
CHEZ_DIR := $(patsubst %/,%,$(dir $(firstword $(wildcard $(dir $(SCHEME))scheme.h $(dir $(SCHEME))../lib/csv$(CHEZ_VERSION)/*/scheme.h))))
MACHINE := $(notdir $(CHEZ_DIR))
SYSTEM := $(shell uname -s)
# The libraries Chez's own configure links its kernel with. A Chez
# configured otherwise, as one without curses, needs others.
SYSTEM_LIBRARIES ?= $(if $(filter Darwin,$(SYSTEM)),-liconv -lm -lncurses,-lm -ltinfo)
# On macOS the cc first on PATH may be one that does not search the
# macOS SDK, such as Nix's GCC. /usr/bin/cc runs Apple's through xcrun,
# which gives it the SDK; the compiler xcrun --find names has none.
ifeq ($(origin CC),default)
CC :=
endif
ifeq ($(strip $(CC)),)
CC := $(if $(filter Darwin,$(SYSTEM)),/usr/bin/cc,cc)
endif
# The program to build: its name, its name in prose, and a folder in a git
# repository, whose commit is the program's version, that holds
# src/NAME.sls and src/NAME/lang.sls and the plugin plugins/start.
NAME ?= example
TITLE ?= Example
PROGRAM ?= $(CURDIR)/example
export NAME TITLE PROGRAM
OBJ := build/obj
space := $() $()
LIBDIRS := $(subst $(space),:,$(foreach root,src $(sort $(wildcard lib/*/src)) build/program/src,$(root)::$(OBJ)/$(root)))

.PHONY: build test test-core test-plugins check-rebuild repl exe clean

# Phony so that Chez, which tracks what each object was built against,
# decides what is stale.
# check.ss exits 1 after reporting what is missing; any other failure means
# SCHEME is not a Chez Scheme that could run it.
build:
	@CC='$(CC)' SYSTEM_LIBRARIES='$(SYSTEM_LIBRARIES)' $(SCHEME) -q --script check.ss $(CHEZ_DIR) < /dev/null; status=$$?; \
	  if [ $$status -gt 1 ]; then echo "$(TITLE) needs threaded Chez Scheme 10.4.1 or later; SCHEME=$(SCHEME) is not it." >&2; fi; \
	  [ $$status = 0 ]
	rm -rf build/program && mkdir -p build/program && cp -Rp $(PROGRAM)/src build/program/src
	$(SCHEME) -q --script build.ss

# The plugins' tests run only once the kernel's pass, so a broken kernel
# fails fast.
test: exe
	$(MAKE) test-core
	$(MAKE) test-plugins

test-core: exe
	sh boot/test-names.sh
	CC='$(CC)' SYSTEM_LIBRARIES='$(SYSTEM_LIBRARIES)' sh boot/test-check.sh $(SCHEME) $(CHEZ_DIR)
	CC='$(CC)' sh boot/test-host.sh $(CHEZ_DIR) $(SYSTEM_LIBRARIES)
	sh boot/test-two-programs.sh $(SCHEME)
	sh boot/test-weak-cas.sh $(SCHEME)
	build/bin/$(NAME) --test tests

test-plugins: exe
	build/bin/$(NAME) --test plugins/*

# Not part of test, since it builds the program a second time.
check-rebuild: exe
	sh boot/check-rebuild.sh

repl: build
	$(SCHEME) --libdirs $(LIBDIRS) --compile-imported-libraries

# One file, so running the program needs no Chez installation. It is linked
# twice, since only the program can compile start and the plugin manager, which
# the second carries. The first has a folder of its own, since one
# started from build/bin meanwhile would write the same objects. The
# second is started, since no other step loads what it carries. The
# plugins that load before any configuration line is read go beside it as
# source; every other plugin comes from a source the configuration names.
# The source of the kernel's libraries goes there too, for a tool that
# reads a plugin's imports.
SHIPPED := plugins test-runner

exe: build
	rm -rf build/first build/boot/carried
	mkdir -p build/boot/fasl $(OBJ)/boot build/bin build/first
	$(call link,build/first/$(NAME))
	printf '%s\n' '$(CC)' > build/bin/c-compiler
	rm -rf build/bin/plugins build/bin/source
	mkdir -p build/bin/plugins build/bin/source
	cp -R $(addprefix plugins/,$(SHIPPED)) $(PROGRAM)/plugins/start build/bin/plugins/
	cp -R src/. $(addsuffix /.,$(wildcard lib/*/src)) build/program/src/. build/bin/source/
	ln -s ../bin/plugins ../bin/c-compiler build/first/
	sh boot/build-plugins.sh build/first/$(NAME)
	$(SCHEME) -q --script boot/carry.ss
	$(call link,build/bin/$(NAME))
	rm -rf build/bin/plugins-cache
	mv build/first/plugins-cache build/bin/
	HOME=/ build/bin/$(NAME) --help > /dev/null

define link
	$(SCHEME) -q --script boot/make-boot.ss $(CHEZ_DIR)
	$(CC) -c -I build/boot -o build/boot/boot-files.o boot/embed.S
	$(CC) -O2 -I$(CHEZ_DIR) -o $(1) boot/main.c boot/host.c build/boot/boot-files.o \
	  $(CHEZ_DIR)/libkernel.a $(CHEZ_DIR)/liblz4.a $(CHEZ_DIR)/libz.a $(SYSTEM_LIBRARIES)
endef

clean:
	rm -rf build
