#!/bin/sh
# Usage: test-weak-cas.sh SCHEME
# On a processor with a weak memory model, as arm64, box-cas! and its like may
# fail though the old value is there, once in many thousands of times. A program
# is made of the same source with ones that fail every other time, so that code
# that takes one failure for an answer is found on any processor.
set -eu
scheme=$1
dir=$(mktemp -d "${TMPDIR:-/tmp}/example-weak-cas.XXXXXX")
trap 'rm -rf "$dir"' EXIT
mkdir -p "$dir/tree" "$dir/home/.config/example"
cp -R Makefile build.ss check.ss boot src lib plugins example "$dir/tree/"
cd "$dir/tree"
rm -rf .git lib/*/.git
cat > src/kernel/weak-cas.sls <<'S'
(library (kernel weak-cas)
  (export box-cas! vector-cas!)
  (import (rename (chezscheme) (box-cas! chez:box-cas!) (vector-cas! chez:vector-cas!)))
  (define calls 0)
  (define (fails?) (set! calls (fx+ calls 1)) (fxodd? calls))
  (define (box-cas! b old new) (and (not (fails?)) (chez:box-cas! b old new)))
  (define (vector-cas! v i old new) (and (not (fails?)) (chez:vector-cas! v i old new))))
S
for file in $(grep -l 'cas!' src/kernel/*.sls | grep -v weak-cas); do
  sed 's/(import (except (chezscheme) exit)/(import (kernel weak-cas) (except (chezscheme) exit box-cas! vector-cas!)/' "$file" > "$dir/weak"
  grep -q '(kernel weak-cas)' "$dir/weak" || { echo "test-weak-cas: $file imports Chez in another way" >&2; exit 1; }
  mv "$dir/weak" "$file"
done
git init -q && git -c user.name=t -c user.email=t@example.org -c commit.gpgsign=false commit -q --allow-empty -m tree
${MAKE:-make} -s exe SCHEME="$scheme" > "$dir/log" 2>&1 || { cat "$dir/log" >&2; exit 1; }

# The thread ends after exit has begun to wait for it, and a paused task has
# to be left first, which are the two waits of an exit.
cat > "$dir/home/.config/example/init.ss" <<'S'
(import (kernel))
(spawn-task (lambda (restore) (suspend (lambda (resume) (void)))))
(define started #f)
(fork-task
  (lambda (restore)
    (dynamic-wind
      void
      (lambda () (set! started #t) (let loop () (loop)))
      (lambda () (let ([until (+ (real-time) 100)]) (let loop () (when (< (real-time) until) (loop))))))))
(spawn-task
  (lambda (restore)
    (let wait () (unless started (suspend (lambda (resume) (resume void))) (wait)))
    (exit 3)))
S
for run in 1 2 3 4 5 6; do
  (cd "$dir/home" && exec env -i HOME="$dir/home" PATH=/usr/bin:/bin "$dir/tree/build/bin/example" < /dev/null > "$dir/said" 2>&1) &
  pid=$!
  tenths=0
  while kill -0 "$pid" 2> /dev/null; do
    tenths=$((tenths + 1))
    if [ "$tenths" -gt 200 ]; then
      kill -KILL "$pid"
      echo "test-weak-cas: run $run never ended; it printed: $(cat "$dir/said")" >&2
      exit 1
    fi
    sleep 0.1
  done
  status=0
  wait "$pid" || status=$?
  [ "$status" = 3 ] || { echo "test-weak-cas: run $run ended with status $status: $(cat "$dir/said")" >&2; exit 1; }
done
echo "test-weak-cas: ok"
