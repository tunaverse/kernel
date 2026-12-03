#!/bin/sh
# The kernel's own tests start programs through the processes plugin,
# which not every system loads, so this checks the program from outside.
set -eu
source=$PWD
dir=$(mktemp -d "${TMPDIR:-/tmp}/tuna-smoke.XXXXXX")
pid=
stream=
cleanup() {
  [ -z "$stream" ] || kill "$stream" 2>/dev/null || :
  [ -z "$pid" ] || kill -KILL "$pid" 2>/dev/null || :
  rm -rf "$dir"
}
trap cleanup EXIT

fail() {
  echo "smoke: $1" >&2
  for f in "$dir"/out "$dir"/err "$dir"/*/.cache/tuna/builds/libraries/*.log; do
    [ ! -s "$f" ] || { echo "--- $f" >&2; cat "$f" >&2; }
  done
  exit 1
}

# The program finds its own folder through the link, as an installed one
# on the PATH does.
ln -s "$source/build/bin/tuna" "$dir/tuna"

home_for() {
  mkdir -p "$1/.config/tuna/lib" "$1/tmp"
}

start() {
  home=$1
  shift
  cd "$home" && exec env -u XDG_CONFIG_HOME -u XDG_DATA_HOME -u XDG_CACHE_HOME -u XDG_RUNTIME_DIR -u TUNA_SOCKET \
    HOME="$home" TMPDIR="$home/tmp" "$dir/tuna" "$@" < /dev/null > "$dir/out" 2> "$dir/err"
}

wait_for() {
  tries=$2
  until eval "$1"; do
    tries=$((tries - 1))
    [ "$tries" -gt 0 ] || return 1
    sleep 1
  done
}

events() {
  grep -c '^event:' "$dir/screen" || :
}

# Layout shows the first buffer there is when it loads, and the plugin
# that would make *scratch* saves it through files, which not every
# system loads.
home=$dir/edit
home_for "$home"
cat > "$home/.config/tuna/init.ss" <<EOF
(source tuna (local "$source"))
(import (tuna))
(use-plugin buffers (config (buffers:make "smoke" "")))
(use-plugin web)
(use-plugin layout)
(use-plugin keys)
(use-plugin editing)
EOF
(start "$home") &
pid=$!

# A first start builds the libraries that are not in the store yet.
wait_for 'grep -q "^Tuna is at " "$dir/out"' 900 || fail "no address printed"
url=$(sed -n 's/^Tuna is at \(.*\)$/\1/p' "$dir/out")
curl -fsS "$url" > "$dir/page" || fail "GET $url failed"
client=$(sed -n "s/.*data-signals:client=\"'\([^']*\)'\".*/\1/p" "$dir/page")
[ -n "$client" ] || fail "no client in the page"

curl -sN "${url}screen?datastar=%7B%22client%22%3A%22$client%22%7D" > "$dir/screen" &
stream=$!
wait_for '[ "$(events)" -gt 0 ]' 30 || fail "no screen sent"
before=$(events)
status=$(curl -sS -o /dev/null -w '%{http_code}' -X POST -H 'content-type: application/json' \
  --data "{\"type\":\"key\",\"key\":\"q\",\"code\":\"KeyQ\",\"modifiers\":[],\"client\":\"$client\",\"seq\":1}" \
  "${url}input")
[ "$status" = 204 ] || fail "POST /input answered $status"
wait_for '[ "$(events)" -gt "$before" ]' 30 || fail "no screen after a key"

kill -TERM "$pid"
set +e
wait "$pid"
status=$?
set -e
pid=
[ "$status" = 0 ] || fail "SIGTERM ended Tuna with status $status"

# As the kernel's restart test runs it: its modules are the user's lib/.
home=$dir/restart
home_for "$home"
cp -R "$source/tests/lib/." "$home/.config/tuna/lib/"
{ cat "$source/tests/exit/restart.ss"; printf '(source tuna (local "%s"))\n' "$source"; } > "$home/.config/tuna/init.ss"
set +e
(start "$home" --plain)
status=$?
set -e
[ "$status" = 3 ] || fail "the restart ended with status $status, not 3"
expected='started with ("--plain")
held file open
exit action
started again with ("--plain")
held file closed
exit action'
[ "$(cat "$home/events")" = "$expected" ] || fail "the restart's events were: $(cat "$home/events")"

echo "smoke: ok"
