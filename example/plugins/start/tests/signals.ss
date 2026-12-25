#!kernel
(import (kernel) (test) (test-runner) (start-test))

(define (file home name) (string-append home "/" name))

(define (ends-by signal)
  (let ([home (string-append (getenv "HOME") "/" (symbol->string signal))])
    (test-runner:make-home! home)
    (call-with-output-file (file home ".config/example/init.ss")
      (lambda (p)
        (put-string p "(import (kernel))\n")
        (put-string p "(on-exit (lambda () (call-with-output-file (string-append (getenv \"HOME\") \"/exited\") (lambda (p) (write 'yes p)) 'replace)))\n")
        (put-string p "(call-with-output-file (string-append (getenv \"HOME\") \"/started\") (lambda (p) (write 'yes p)) 'replace)\n"))
      'replace)
    (let ([example (start-test:start (start-test:example) home '() '())])
      (test-runner:wait-until (lambda () (file-exists? (file home "started"))))
      (start-test:signal! example signal)
      (let-values ([(status output errors) (start-test:wait example)])
        (list status (file-exists? (file home "exited")))))))

(test "SIGTERM ends Example as exit does, running every exit action, as Emacs's kill-emacs does"
  (check-equal? '(0 #t) (ends-by 'term)))

(test "SIGHUP ends Example as exit does, running every exit action"
  (check-equal? '(0 #t) (ends-by 'hup)))
