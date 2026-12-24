#!tuna
(import (tuna) (test) (test-runner))

(test-runner:skip-file "no-such-program not installed")

(test "never run"
  (check #f))
