#!/bin/sh
# Usage: install.sh [--build]
set -eu
repository=https://github.com/tunaverse/kernel
program=$HOME/.local/share/tuna/program

build=
for argument; do
  case $argument in
    --build) build=yes ;;
    *) echo "Usage: install.sh [--build]" >&2; exit 2 ;;
  esac
done

missing=
if [ -n "$build" ]; then
  # Homebrew names Chez's program chez.
  scheme=${SCHEME:-$(command -v scheme || command -v chez || true)}
  for tool in git make; do
    command -v "$tool" > /dev/null || missing="$missing $tool,"
  done
  if [ -z "$scheme" ]; then
    missing="$missing threaded Chez Scheme 10.4.1 or later (set SCHEME to it or put scheme or chez on PATH),"
  fi
else
  for tool in curl tar uname; do
    command -v "$tool" > /dev/null || missing="$missing $tool,"
  done
  if command -v sha256sum > /dev/null; then
    sha256="sha256sum"
  elif command -v shasum > /dev/null; then
    sha256="shasum -a 256"
  else
    missing="$missing sha256sum or shasum,"
  fi
fi
if [ -n "$missing" ]; then
  echo "Installing Tuna needs${missing%,}." >&2
  exit 1
fi

if [ -z "$build" ]; then
  case $(uname -s)-$(uname -m) in
    Linux-x86_64) machine=linux-x86-64 ;;
    Linux-aarch64 | Linux-arm64) machine=linux-arm64 ;;
    Darwin-arm64) machine=macos-arm64 ;;
    Darwin-x86_64) machine=macos-x86-64 ;;
    *) echo "Tuna has no release for $(uname -s) on $(uname -m); install.sh --build builds it from source." >&2; exit 1 ;;
  esac
fi

# The new program is made beside the installed one, so the swap is two
# renames and never leaves a half-written program in place.
mkdir -p "$(dirname "$program")" "$HOME/.local/bin"
work=$(mktemp -d "$program.new.XXXXXX")
trap 'rm -rf "$work"' EXIT
if [ -n "$build" ]; then
  git clone -q --depth 1 "$repository" "$work/source"
  # The program is built from src and the libraries in lib alone, so the
  # submodules of chez-lang, Chez's own sources among them, are not fetched.
  git -C "$work/source" submodule update -q --init -- lib
  make -C "$work/source" exe SCHEME="$scheme"
  mv "$work/source/build/bin" "$work/program"
else
  asset=tuna-$machine.tar.gz
  curl -fsSL -o "$work/$asset" "$repository/releases/latest/download/$asset"
  curl -fsSL -o "$work/SHA256SUMS" "$repository/releases/latest/download/SHA256SUMS"
  (cd "$work" && grep " $asset\$" SHA256SUMS | $sha256 -c - > /dev/null)
  mkdir "$work/program"
  tar xzf "$work/$asset" -C "$work/program"
fi

rm -rf "$program.old"
[ ! -e "$program" ] || mv "$program" "$program.old"
mv "$work/program" "$program"
rm -rf "$program.old"
ln -sf "$program/tuna" "$HOME/.local/bin/tuna"
echo "Installed $("$HOME/.local/bin/tuna" --version) as $HOME/.local/bin/tuna."
