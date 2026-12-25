#!/bin/sh
# Usage: test-two-programs.sh SCHEME
# A second program is made of the same source, as another release is, since
# only a link gives one a plugin manager, and so a name, of its own.
set -eu
scheme=$1
dir=$(mktemp -d "${TMPDIR:-/tmp}/example-two-programs.XXXXXX")
trap 'rm -rf "$dir"' EXIT
mkdir -p "$dir/tree/build" "$dir/home/.config/example/lib"
cp -R Makefile build.ss check.ss boot src lib plugins "$dir/tree/"
cp -Rp build/bin "$dir/first"
(cd "$dir/tree" && rm -rf .git lib/*/.git && git init -q && git -c user.name=t -c user.email=t@example.org -c commit.gpgsign=false commit -q --allow-empty -m tree &&
  ${MAKE:-make} -s exe SCHEME="$scheme" > "$dir/log" 2>&1) || { cat "$dir/log" >&2; exit 1; }
printf '#!kernel\n(plugin a)\n(define (who) "mine")\n' > "$dir/home/.config/example/lib/a.sls"
printf '(import (kernel) (a))\n(display (a:who))\n(exit)\n' > "$dir/home/.config/example/init.ss"

start() {
  said=$(cd "$dir/home" && env -i HOME="$dir/home" PATH=/usr/bin:/bin EXAMPLE_COMPILED="$dir/compiled" "$1/example" < /dev/null 2>&1)
  [ "$said" = mine ] || { echo "test-two-programs: $1 printed: $said" >&2; exit 1; }
}
objects() { find "$dir/compiled" -name '*.so' -exec ls -i {} + | sort; }

start "$dir/first"
start "$dir/tree/build/bin"
before=$(objects)
[ "$(echo "$before" | wc -l)" -eq 2 ] || { echo "test-two-programs: not one object for each program: $before" >&2; exit 1; }
start "$dir/first"
start "$dir/tree/build/bin"
[ "$before" = "$(objects)" ] || { echo "test-two-programs: a switch between two programs compiled again" >&2; exit 1; }

# An update while neither runs: the first program with the second's folder.
cp "$dir/first/example" "$dir/tree/build/bin/example"
start "$dir/tree/build/bin"
[ "$before" = "$(objects)" ] || { echo "test-two-programs: the program loaded another one's plugin manager" >&2; exit 1; }
echo "test-two-programs: ok"
