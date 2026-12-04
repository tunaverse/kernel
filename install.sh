#!/bin/sh
set -eu
source=$HOME/.local/share/tuna/source
config=${XDG_CONFIG_HOME:-$HOME/.config}/tuna
# Homebrew names Chez's program chez.
scheme=${SCHEME:-$(command -v scheme || command -v chez || true)}

missing=
for tool in git make; do
  command -v "$tool" > /dev/null || missing="$missing $tool,"
done
if [ -z "$scheme" ]; then
  missing="$missing threaded Chez Scheme 10.4.1 or later (set SCHEME to it or put scheme or chez on PATH),"
fi
if [ -n "$missing" ]; then
  echo "Tuna needs${missing%,}." >&2
  exit 1
fi

# The program is built from src and the libraries in lib alone, so the
# submodules of chez-lang, Chez's own sources among them, are not fetched.
if [ -d "$source" ]; then
  git -C "$source" pull --ff-only
else
  git clone https://github.com/jaybonthius/tuna "$source"
fi
git -C "$source" submodule update --init lib/chez-lang lib/chez-ansi lib/chez-log lib/chez-progress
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
