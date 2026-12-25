#!kernel
(import (test))

(test "one is two"
  (check-equal? 1 2))

(display "ran to the end")
