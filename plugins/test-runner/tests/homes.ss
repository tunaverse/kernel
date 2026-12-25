#!kernel
(import (kernel) (test) (test-runner))

(test "run-paths deletes each file's home when the file ends, while other files still run"
  (putenv "ENDED_HOME" (string-append (getenv "HOME") "/ended-home"))
  (check-equal? #t (test-runner:run-paths '("runner/homes"))))
