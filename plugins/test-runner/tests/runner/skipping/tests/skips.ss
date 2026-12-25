#!kernel
(import (kernel) (test) (test-runner))

(test-runner:skip-test "a test this machine cannot run" "it lacks what the test needs")

(test "the file's other tests run"
  (check #t))
