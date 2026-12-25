#!kernel
(import (kernel) (test) (property))

(test "a test file can state properties"
  (check-property ([xs (list-of (integer-in 0 9) 0 9)])
    (check-equal? xs (reverse (reverse xs)))))
