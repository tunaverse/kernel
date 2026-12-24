#!/bin/sh
set -eu
tuna=${1:?usage: build-plugins.sh TUNA}
case $tuna in
  /*) ;;
  *) tuna=$PWD/$tuna ;;
esac
bin=$(dirname "$tuna")
rm -rf "$bin/plugins-cache" "$bin/libraries" "$bin/libraries-cache"

# tuna --install compiles each plugin the program carries, so one that
# fails to compile, or compiles with a warning, fails the build; its steps
# go to standard error too, so a warning is told by the "! " that starts
# each of Tuna's reports.
home=$(mktemp -d "${TMPDIR:-/tmp}/tuna-build-plugins.XXXXXX")
trap 'rm -rf "$home"' EXIT
mkdir -p "$home/.config/tuna"
# Every module, since one a user's plugin alone imports would otherwise be
# compiled by each user.
(cd "$bin/plugins" && find */src -name '*.sls') |
  sed -e '/^start\//d' -e '/^plugins\//d' -e 's|^[^/]*/src/||' -e 's|\.sls$||' -e 's|/| |g' -e 's|.*|(import (&))|' > "$home/.config/tuna/init.ss"
status=0
(cd "$home" && HOME="$home" env -u XDG_CONFIG_HOME -u XDG_DATA_HOME -u XDG_CACHE_HOME -u TUNA_STORE -u TUNA_COMPILED \
  "$tuna" --install < /dev/null 2> "$home/errors") || status=$?
if [ "$status" -ne 0 ] || grep -q '^! ' "$home/errors"; then
  cat "$home/errors" >&2
  echo "tuna --install failed with status $status" >&2
  exit 1
fi
for compiled in "$home"/.cache/tuna/compiled/*/*; do
  cp -R "$compiled/program/plugins-cache/." "$bin/plugins-cache/"
  [ ! -d "$compiled/libraries" ] || cp -R "$compiled/libraries" "$bin/libraries-cache"
done
for library in "$home"/.local/share/tuna/store/libraries/*/*/; do
  [ -d "$library" ] || continue
  folder=$bin/libraries/$(basename "$(dirname "$library")")
  mkdir -p "$folder"
  cp -R "${library%/}" "$folder/"
  find "$folder" -name .git -prune -exec rm -rf {} +
done
