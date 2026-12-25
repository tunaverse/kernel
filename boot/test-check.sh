#!/bin/sh
set -eu
scheme=$1
chez_dir=${2:-}
source=$PWD
system=$(uname -s)
dir=$(mktemp -d "${TMPDIR:-/tmp}/example-test-check.XXXXXX")
trap 'rm -rf "$dir"' EXIT
failures=0

fail() {
  echo "test-check: $case: $1" >&2
  failures=$((failures + 1))
}

run() {
  set +e
  "$@" > "$dir/out" 2>&1
  status=$?
  set -e
}

expect_status() {
  [ "$status" = "$1" ] || fail "status $status, not $1; printed: $(cat "$dir/out")"
}

expect() {
  grep -qF -- "$1" "$dir/out" || fail "no \"$1\" in: $(cat "$dir/out")"
}

# A PATH of only these, so every tool the check looks for and is not given
# here is missing.
bare_path() {
  mkdir -p "$1"
  for tool in mktemp rm cat; do
    ln -sf "$(command -v "$tool")" "$1/$tool"
  done
}

fake() {
  printf '#!/bin/sh\n%s\n' "$2" > "$1"
  chmod +x "$1"
}

case="this machine passes"
run "$scheme" -q --script check.ss $chez_dir
expect_status 0
[ ! -s "$dir/out" ] || fail "printed: $(cat "$dir/out")"

# Top-level definitions shadow Chez's own, so check.ss runs as if under
# an older, unthreaded Chez on an older glibc.
case="an old Chez on an old glibc"
cat > "$dir/old-chez.ss" <<'EOF'
(define (scheme-version-number) (values 9 5 8))
(define (threaded?) #f)
(define-syntax foreign-procedure
  (syntax-rules () [(_ name arguments result) (lambda () "2.31")]))
(load "check.ss")
EOF
run "$scheme" -q --script "$dir/old-chez.ss" $chez_dir
expect_status 1
expect "Chez Scheme needed threaded 10.4.1 or later, found unthreaded 9.5.8."
if [ "$system" = Linux ]; then
  expect "glibc needed 2.34, found 2.31."
fi

case="an unthreaded Chez 10.4.1"
printf '(define (threaded?) #f)\n(load "check.ss")\n' > "$dir/unthreaded.ss"
run "$scheme" -q --script "$dir/unthreaded.ss" $chez_dir
expect_status 1
expect "Chez Scheme needed threaded 10.4.1 or later, found unthreaded 10.4.1."

case="an older Chez 10.4.0"
printf '(define (scheme-version-number) (values 10 4 0))\n(load "check.ss")\n' > "$dir/older.ss"
run "$scheme" -q --script "$dir/older.ss" $chez_dir
expect_status 1
expect "Chez Scheme needed threaded 10.4.1 or later, found threaded 10.4.0."

case="a later Chez 10.5.0"
printf '(define (scheme-version-number) (values 10 5 0))\n(load "check.ss")\n' > "$dir/later.ss"
run "$scheme" -q --script "$dir/later.ss" $chez_dir
expect_status 0
[ ! -s "$dir/out" ] || fail "printed: $(cat "$dir/out")"

case="no Chez development files"
mkdir "$dir/empty"
run "$scheme" -q --script check.ss "$dir/empty"
expect_status 1
expect "Chez Scheme's development files needed scheme.h, libkernel.a, liblz4.a, libz.a, petite.boot and scheme.boot, found none of them in $dir/empty."
run "$scheme" -q --script check.ss
expect_status 1
expect "Chez Scheme's development files needed scheme.h, libkernel.a, liblz4.a, libz.a, petite.boot and scheme.boot, found no folder holding them."

case="a Chez whose machine type is not that of its development files"
machine=$(basename "$chez_dir")
if [ "$machine" = tarm64osx ]; then other=ta6le; else other=tarm64osx; fi
mkdir "$dir/$other"
for f in scheme.h libkernel.a liblz4.a libz.a petite.boot scheme.boot; do
  ln -s "$chez_dir/$f" "$dir/$other/$f"
done
run "$scheme" -q --script check.ss "$dir/$other"
expect_status 1
expect "Chez Scheme's machine type needed $other, found $machine. Set SCHEME to the scheme whose development files are in $dir/$other."
[ "$(grep -c "needed" "$dir/out")" = 1 ] || fail "not one failure: $(cat "$dir/out")"

case="make build stops when the check fails"
printf '#!/bin/sh\necho "$*" >> "%s/calls"\nexec "%s" "$@"\n' "$dir" "$scheme" > "$dir/logged-scheme"
chmod +x "$dir/logged-scheme"
run ${MAKE:-make} -s -C "$source" build SCHEME="$dir/logged-scheme" CHEZ_DIR="$dir/empty"
[ "$status" != 0 ] || fail "make build passed"
expect "Chez Scheme's development files needed"
! grep -qF "is not it" "$dir/out" || fail "printed the message for a SCHEME that is not Chez"
! grep -qF build.ss "$dir/calls" || fail "ran build.ss after the check failed"

case="old and missing tools"
bare_path "$dir/old"
fake "$dir/old/git" 'echo "git version 2.1.4"'
run env -u CC PATH="$dir/old" "$scheme" -q --script check.ss $chez_dir
expect_status 1
expect "git needed 2.13, found 2.1.4."
expect "cc needed, found none."
expect "tar needed, found none."
[ "$(grep -c "needed" "$dir/out")" = 3 ] || fail "not three failures: $(cat "$dir/out")"

case="a C compiler that cannot link the terminal library or assemble .incbin"
bare_path "$dir/cc"
for tool in git tar; do
  ln -sf "$(command -v "$tool")" "$dir/cc/$tool"
done
fake "$dir/cc/cc" 'for a in "$@"; do
  case "$a" in
    -ltinfo|-lncurses) echo "cannot find $a" >&2; exit 1 ;;
    *.S) echo "unknown directive .incbin" >&2; exit 1 ;;
  esac
done
exec '"$(command -v "${CC:-cc}")"' "$@"'
run env -u CC PATH="$dir/cc" "$scheme" -q --script check.ss $chez_dir
expect_status 1
expect "the libraries Chez Scheme uses needed, found none: $dir/cc/cc ("
expect ") cannot link $SYSTEM_LIBRARIES."
expect "an assembler needed, found $dir/cc/cc ("
expect "), which cannot assemble .incbin."
[ "$(grep -c "needed" "$dir/out")" = 2 ] || fail "not two failures: $(cat "$dir/out")"

case="a Chez that links other libraries"
run env SYSTEM_LIBRARIES="-lm" "$scheme" -q --script check.ss $chez_dir
expect_status 0
run env SYSTEM_LIBRARIES="-lno-such-library" "$scheme" -q --script check.ss $chez_dir
expect_status 1
expect "cannot link -lno-such-library."

# As Nix's GCC on macOS, which does not search the macOS SDK.
case="a cc first on PATH that is not Apple's and links nothing"
mkdir "$dir/other"
fake "$dir/other/cc" 'if [ "$1" = --version ]; then echo "gcc (GCC) 15.1.0"; exit 0; fi
echo "ld: library not found" >&2; exit 1'
run env -u CC PATH="$dir/other:$PATH" "$scheme" -q --script check.ss $chez_dir
expect_status 1
expect "the libraries Chez Scheme uses needed, found none: $dir/other/cc (gcc (GCC) 15.1.0) cannot link $SYSTEM_LIBRARIES."
if [ "$system" = Darwin ]; then
  expect "It is not Apple's compiler, which searches the macOS SDK; set CC to /usr/bin/cc."
fi

# The inner make is no part of an outer one, whose command-line CC would
# reach it through MAKEFLAGS.
case="make takes CC from the environment, else on macOS Apple's /usr/bin/cc, over a cc first on PATH"
if [ "$system" = Darwin ]; then default_cc=/usr/bin/cc; else default_cc=cc; fi
for given in unset "" "$dir/other/cc"; do
  if [ "$given" = unset ]; then
    run env -u CC -u MAKEFLAGS -u MAKELEVEL -u MFLAGS PATH="$dir/other:$PATH" ${MAKE:-make} -n -C "$source" exe SCHEME="$scheme"
    used=$default_cc
  else
    run env -u MAKEFLAGS -u MAKELEVEL -u MFLAGS CC="$given" PATH="$dir/other:$PATH" ${MAKE:-make} -n -C "$source" exe SCHEME="$scheme"
    used=${given:-$default_cc}
  fi
  expect_status 0
  expect "CC='$used' SYSTEM_LIBRARIES='$SYSTEM_LIBRARIES' $scheme -q --script check.ss"
  grep -qxF "$used -c -I build/boot -o build/boot/boot-files.o boot/embed.S" "$dir/out" || fail "no line assembles with $used: $(cat "$dir/out")"
  expect "printf '%s\\n' '$used' > build/bin/c-compiler"
done

case="a CC that names no program"
run env CC="$dir/no-such-cc" "$scheme" -q --script check.ss $chez_dir
expect_status 1
expect "$dir/no-such-cc needed, found none. Set CC to an installed C compiler, or unset CC."
[ "$(grep -c "needed" "$dir/out")" = 1 ] || fail "not one failure: $(cat "$dir/out")"

case="a SCHEME that is not Chez"
fake "$dir/not-chez" 'echo "not-chez: unknown option -q" >&2; exit 2'
run ${MAKE:-make} -s -C "$source" build SCHEME="$dir/not-chez"
[ "$status" != 0 ] || fail "make build passed"
expect "Example needs threaded Chez Scheme 10.4.1 or later; SCHEME=$dir/not-chez is not it."

# The program is put beside no checkout, so a file taken from one would
# not be found.
case="plain Chez expands the kernel's source beside the program"
mkdir "$dir/shipped"
cp -R build/bin/source build/bin/plugins "$dir/shipped/"
cat > "$dir/shipped/expand.ss" <<'EOF'
(library-directories '(("source" . "objects") ("plugins/plugins/src" . "objects")))
(eval '(import (lang loader)))
(eval '(install-loader!))
(expand '(import (kernel) (kernel program) (plugins)))
(unless (member '(plugins) (library-list)) (exit 1))
EOF
run sh -c 'cd "$1" && exec "$2" -q --script expand.ss' sh "$dir/shipped" "$scheme"
expect_status 0

case="plain Chez expands the kernel's source as a checkout has it before a build"
mkdir "$dir/unbuilt"
cp -R build/bin/source "$dir/unbuilt/"
rm "$dir/unbuilt/source/kernel/program.txt" "$dir/unbuilt/source/kernel/version.txt" "$dir/unbuilt/source/kernel/origin.txt"
printf '%s\n' "(library-directories '((\"source\" . \"objects\")))" "(eval '(import (lang loader)))" "(eval '(install-loader!))" "(expand '(import (kernel) (kernel lang)))" > "$dir/unbuilt/expand.ss"
run sh -c 'cd "$1" && exec "$2" -q --script expand.ss' sh "$dir/unbuilt" "$scheme"
expect_status 0

case="plain Chez judges what a #!kernel file imports, with no program running"
mkdir "$dir/files"
printf '#!example\n(plugin alone)\n(define (f) 1)\n' > "$dir/files/alone.sls"
printf '#!kernel\n(plugin leaf)\n(define (f) 1)\n' > "$dir/files/leaf.sls"
printf '#!kernel\n(plugin shares)\n(import (kernel) (leaf))\n(define (f) (leaf:f))\n' > "$dir/files/shares.sls"
printf '#!kernel\n(plugin takes)\n(import (alone))\n(define (f) (alone:f))\n' > "$dir/files/takes.sls"
sed -e "s|(library-directories '(|&(\"$dir/files\" . \"objects\") |" -e 's|^(expand .*|(expand (list (quote import) (read (open-input-string (getenv "IMPORT")))))|' -e '$d' "$dir/shipped/expand.ss" > "$dir/shipped/one.ss"
expand_one() { run env IMPORT="$1" sh -c 'cd "$1" && exec "$2" -q --script one.ss' sh "$dir/shipped" "$scheme"; }
expand_one "(shares)"
expect_status 0
expand_one "(takes)"
[ "$status" != 0 ] || fail "took a file that imports a program's plugin"
expect "a #!kernel file cannot import (alone): only Example has it"

[ "$failures" = 0 ] || exit 1
echo "test-check: ok"
