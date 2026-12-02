#!/bin/sh
set -eu
source=$HOME/.local/share/tuna/source
config=${XDG_CONFIG_HOME:-$HOME/.config}/tuna
scheme=${SCHEME:-$(command -v scheme || true)}

missing=
for tool in git cc make; do
  command -v "$tool" > /dev/null || missing="$missing $tool,"
done
if [ -z "$scheme" ] ||
   ! echo '(exit (if (and (threaded?) (string=? (scheme-version) "Chez Scheme Version 10.4.1")) 0 1))' |
     "$scheme" -q > /dev/null 2>&1; then
  missing="$missing threaded Chez Scheme 10.4.1 (set SCHEME to it or put scheme on PATH),"
fi
if [ -n "$missing" ]; then
  echo "Tuna needs${missing%,}." >&2
  exit 1
fi

# The program is built from src and lib/chez-lang/src alone, so the
# submodules of chez-lang, Chez's own sources among them, are not fetched.
if [ -d "$source" ]; then
  git -C "$source" pull --ff-only
else
  git clone https://github.com/jaybonthius/tuna "$source"
fi
git -C "$source" submodule update --init lib/chez-lang
make -C "$source" exe SCHEME="$scheme"
commit=$(git -C "$source" rev-parse HEAD)
mkdir -p "$HOME/.local/bin" "$config"
ln -sf "$source/build/bin/tuna" "$HOME/.local/bin/tuna"
# The plugins come from the same commit as the program, so the two match.
if [ ! -e "$config/init.ss" ]; then
  sed "s|^(source tuna (git \"https://github.com/jaybonthius/tuna\"))|(source tuna (git \"https://github.com/jaybonthius/tuna\") (commit \"$commit\"))|" \
    "$source/init.example.ss" > "$config/init.ss"
  echo "Wrote $config/init.ss, the plugins Tuna loads; edit it to choose others."
  "$HOME/.local/bin/tuna" --install
else
  "$HOME/.local/bin/tuna" --update
fi
echo "Run $HOME/.local/bin/tuna and open the address it prints in a browser."
