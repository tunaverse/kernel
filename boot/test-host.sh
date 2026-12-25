#!/bin/sh
# Example in a process that is not its own: it ends by returning, hands a
# restart to its host, and leaves the host's signals as it found them.
set -eu
chez_dir=$1
shift
dir=$(mktemp -d "${TMPDIR:-/tmp}/example-test-host.XXXXXX")
trap 'rm -rf "$dir"' EXIT
$CC -O2 -I"$chez_dir" -Iboot -o "$dir/host" boot/test-host.c boot/host.c build/boot/boot-files.o \
  "$chez_dir/libkernel.a" "$chez_dir/liblz4.a" "$chez_dir/libz.a" "$@" -lpthread
mkdir -p "$dir/home/.config/example"

expect() {
  printf '%s\n' "$1" > "$dir/home/.config/example/init.ss"
  (cd "$dir/home" && HOME="$dir/home" env -u XDG_CONFIG_HOME -u XDG_DATA_HOME -u XDG_CACHE_HOME "$dir/host" "$OLDPWD/build/bin/example" < /dev/null > "$dir/out" 2>&1) || true
  [ "$(cat "$dir/out")" = "$2" ] || { echo "test-host: $1 printed: $(cat "$dir/out")" >&2; exit 1; }
}

expect '(import (kernel)) (write (command-line-arguments)) (newline) (on-exit (lambda () (display "ending\n"))) (exit 7)' '("one" "two words")
ending
status 7, restart 0
interrupted 1'
expect '(import (kernel)) (on-exit (lambda () (display "ending\n"))) (restart)' 'ending
status 0, restart 1
interrupted 1'
echo "test-host: ok"
