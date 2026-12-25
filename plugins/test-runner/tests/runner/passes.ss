#!kernel
(import (kernel) (test) (test-runner-test))

(test "a test file's owner is named after its plugin and its path under tests/"
  (check-equal? '(test-file test-runner runner passes) (current-owner)))

(test "a plugin's test modules in tests/lib are found as the plugin's own"
  (check-equal? 42 (test-runner-test:answer)))

;; The working folder is the home itself, though its path may spell it
;; through another link, as /private/var for /var on macOS.
(test "a test file runs in a home of its own"
  (call-with-output-file "here" (lambda (p) (void)))
  (check (file-exists? (string-append (getenv "HOME") "/here"))))
