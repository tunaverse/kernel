(import (tuna) (test) (test-runner))

(define (running? pid) (file-exists? (format "/proc/~a/cmdline" pid)))

(test "the program the other file held, and its holder, end while this file still runs"
  (let ([file (getenv "HELD_PIDS")])
    (test-runner:wait-until (lambda () (file-exists? file)))
    (let ([pids (call-with-input-file file read)])
      (test-runner:wait-until (lambda () (not (exists running? pids)))))))
