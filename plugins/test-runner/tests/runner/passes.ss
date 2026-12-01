(import (tuna) (test) (test-runner-test))

(test "a test file's owner is named after its plugin and its path under tests/"
  (check-equal? '(test-file test-runner runner passes) (owner-name (current-owner))))

(test "a plugin's test modules in tests/lib are found as the plugin's own"
  (check-equal? 42 (test-runner-test:answer)))

(test "a test file runs in a home of its own"
  (check-equal? (current-directory) (getenv "HOME")))
