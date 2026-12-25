#!kernel
(import (kernel) (test-runner))

(call-with-output-file (getenv "SEEN_TREE") (lambda (o) (write (test-runner:plugins-folder) o)) 'replace)
