SCHEME ?= /usr/lib/csv10.4.1/ta6le/scheme
# make install puts scheme in PREFIX/bin, away from the archives Tuna
# links, which go in PREFIX/lib/csvVERSION/MACHINE.
CHEZ_VERSION := $(shell $(SCHEME) --version 2>&1)
CHEZ_DIR := $(patsubst %/,%,$(dir $(firstword $(wildcard $(dir $(SCHEME))scheme.h $(dir $(SCHEME))../lib/csv$(CHEZ_VERSION)/*/scheme.h))))
MACHINE := $(notdir $(CHEZ_DIR))
# The libraries Chez's own configure links its kernel with.
SYSTEM_LIBRARIES := $(if $(filter %osx,$(MACHINE)),-liconv -lm -lncurses,-lm -ltinfo)
# On macOS the cc first on PATH may be one that does not search the
# macOS SDK, such as Nix's GCC. /usr/bin/cc runs Apple's through xcrun,
# which gives it the SDK; the compiler xcrun --find names has none.
ifeq ($(origin CC),default)
CC :=
endif
ifeq ($(strip $(CC)),)
CC := $(if $(filter Darwin,$(shell uname -s)),/usr/bin/cc,cc)
endif
OBJ := build/obj
LIBDIRS := src::$(OBJ)/src:lib/chez-lang/src::$(OBJ)/lib/chez-lang/src:lib/chez-ansi/src::$(OBJ)/lib/chez-ansi/src:lib/chez-log/src::$(OBJ)/lib/chez-log/src:lib/chez-progress/src::$(OBJ)/lib/chez-progress/src

.PHONY: build test test-core test-plugins check-rebuild repl exe clean

# Phony so that Chez, which tracks what each object was built against,
# decides what is stale.
# check.ss exits 1 after reporting what is missing; any other failure means
# SCHEME is not a Chez Scheme that could run it.
build:
	@CC='$(CC)' $(SCHEME) -q --script check.ss $(CHEZ_DIR) < /dev/null; status=$$?; \
	  if [ $$status -gt 1 ]; then echo "Tuna needs threaded Chez Scheme 10.4.1 or later; SCHEME=$(SCHEME) is not it." >&2; fi; \
	  [ $$status = 0 ]
	$(SCHEME) -q --script build.ss

# The plugins' tests run only once the kernel's pass, so a broken kernel
# fails fast.
test: exe
	$(MAKE) test-core
	$(MAKE) test-plugins

test-core: exe
	CC='$(CC)' sh boot/test-check.sh $(SCHEME) $(CHEZ_DIR)
	build/bin/tuna --test tests

# Every test runs on the kernel, its build, its CI and the plugins the
# program carries, whether or not its imports name them, so with BASE a
# change to any of these runs every plugin test. tests/ is the kernel's, which
# test-core runs whole. Git drops a path an excluding pathspec matches,
# so the carried plugins are asked for apart.
OUTSIDE_PLUGINS := . ':!plugins' ':!tests' ':!README.md' ':!.gitignore' ':!init.example.ss'

test-plugins: exe
ifeq ($(BASE),)
	build/bin/tuna --test plugins/*
else
	@base=$$(git merge-base '$(BASE)' HEAD) || exit 1; \
	changed() { git diff --no-renames --name-only "$$base" -- "$$@"; git ls-files --others --exclude-standard -- "$$@"; }; \
	all=$$( { changed $(OUTSIDE_PLUGINS); changed $(addprefix plugins/,$(SHIPPED)); } | head -n 1); \
	if [ -n "$$all" ]; then \
	  echo "every plugin test: $$all changed since $(BASE)"; exec build/bin/tuna --test plugins/*; \
	fi; \
	exec build/bin/tuna --test --affected='$(BASE)' plugins/*
endif

# Not part of test, since it builds Tuna a second time.
check-rebuild: exe
	sh boot/check-rebuild.sh

repl: build
	$(SCHEME) --libdirs $(LIBDIRS) --compile-imported-libraries

# One file, so running Tuna needs no Chez installation. The plugins that
# load before any configuration line is read go beside it as source;
# every other plugin comes from a source the configuration names.
SHIPPED := start plugins test-runner

exe: build
	mkdir -p build/boot/fasl $(OBJ)/boot build/bin
	$(SCHEME) -q --script boot/make-boot.ss $(CHEZ_DIR)
	$(CC) -c -I build/boot -o build/boot/boot-files.o boot/embed.S
	$(CC) -O2 -I$(CHEZ_DIR) -o build/bin/tuna boot/main.c build/boot/boot-files.o \
	  $(CHEZ_DIR)/libkernel.a $(CHEZ_DIR)/liblz4.a $(CHEZ_DIR)/libz.a $(SYSTEM_LIBRARIES)
	printf '%s\n' '$(CC)' > build/bin/c-compiler
	rm -rf build/bin/plugins build/bin/plugins-cache
	mkdir -p build/bin/plugins
	cp -R $(addprefix plugins/,$(SHIPPED)) build/bin/plugins/
	sh boot/build-plugins.sh build/bin/tuna

clean:
	rm -rf build
