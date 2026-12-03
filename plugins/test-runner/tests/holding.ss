(import (tuna) (test) (test-runner))
;; The files this one runs import it, so a system that does not load it
;; skips this file too.
(import (processes))

(test "run-paths deletes each file's home when the file ends, so the programs it held end while other files still run"
  (putenv "HELD_PIDS" (string-append (getenv "HOME") "/held-pids"))
  (check-equal? #t (test-runner:run-paths '("runner/holding"))))
