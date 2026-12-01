(import (tuna) (exit log))

(on-exit (lambda () (exit/log:note! "exit action")))

(define marker (string-append (getenv "HOME") "/restarted"))

(if (file-exists? marker)
    (begin
      (exit/log:note! (format "started again with ~s" (command-line-arguments)))
      (exit 3))
    (begin
      (call-with-output-file marker (lambda (p) (void)))
      (exit/log:note! (format "started with ~s" (command-line-arguments)))
      (restart)))
