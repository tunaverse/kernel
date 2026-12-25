#!/bin/sh
# The kernel names no program that is built on it. The brackets keep this
# file from naming one itself.
set -eu
names='[t]una|[c]hai([^n]|$)'
found=$({ git grep -n -i -E --untracked "$names" || true; } && { git ls-files -co --exclude-standard | grep -i -E "$names" || true; })
[ -z "$found" ] || { echo "test-names: the repository names a program built on it:" >&2; echo "$found" >&2; exit 1; }
echo "test-names: ok"
