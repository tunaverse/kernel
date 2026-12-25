#!kernel
(import (kernel))

(let ([file (getenv "ENDED_HOME")])
  (call-with-output-file (string-append file ".new") (lambda (o) (write (getenv "HOME") o)))
  (rename-file (string-append file ".new") file))
