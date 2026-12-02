SCHEME ?= /usr/lib/csv10.4.1/ta6le/scheme
# make install puts scheme in PREFIX/bin, away from the archives Tuna
# links, which go in PREFIX/lib/csvVERSION/MACHINE.
CHEZ_VERSION := $(shell $(SCHEME) --version 2>&1)
CHEZ_DIR := $(patsubst %/,%,$(dir $(firstword $(wildcard $(dir $(SCHEME))scheme.h $(dir $(SCHEME))../lib/csv$(CHEZ_VERSION)/*/scheme.h))))
OBJ := build/obj
LIBDIRS := src::$(OBJ)/src:lib/chez-lang/src::$(OBJ)/lib/chez-lang/src

.PHONY: build test check-rebuild repl exe clean

# Phony so that Chez, which tracks what each object was built against,
# decides what is stale.
# check.ss exits 1 after reporting what is missing; any other failure means
# SCHEME is not a Chez Scheme that could run it.
build:
	@$(SCHEME) -q --script check.ss $(CHEZ_DIR) < /dev/null; status=$$?; \
	  if [ $$status -gt 1 ]; then echo "Tuna needs threaded Chez Scheme 10.4.1 or later; SCHEME=$(SCHEME) is not it." >&2; fi; \
	  [ $$status = 0 ]
	$(SCHEME) -q --script build.ss

test: exe
	sh boot/test-check.sh $(SCHEME) $(CHEZ_DIR)
	build/bin/tuna --test tests plugins/*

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
	cd build/boot && ld -r -b binary -z noexecstack -o boot-files.o petite.boot scheme.boot tuna.boot
	cc -O2 -I$(CHEZ_DIR) -o build/bin/tuna boot/main.c build/boot/boot-files.o \
	  $(CHEZ_DIR)/libkernel.a $(CHEZ_DIR)/liblz4.a $(CHEZ_DIR)/libz.a -lm -ltinfo
	rm -rf build/bin/plugins build/bin/plugins-cache
	mkdir -p build/bin/plugins
	cp -R $(addprefix plugins/,$(SHIPPED)) build/bin/plugins/
	sh boot/build-plugins.sh build/bin/tuna

clean:
	rm -rf build
