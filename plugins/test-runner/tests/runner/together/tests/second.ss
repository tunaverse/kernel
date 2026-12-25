#!kernel
(import (kernel) (test) (test-runner))

(let ([folder (getenv "TOGETHER")])
  (call-with-output-file (string-append folder "/second") (lambda (p) (void)))
  (test "the first file runs while this one does"
    (test-runner:wait-until (lambda () (file-exists? (string-append folder "/first"))))))
