#!tuna
(import (tuna) (test) (test-runner) (start-test))

(define (file home name) (string-append home "/" name))

(define (ends-by signal)
  (let ([home (string-append (getenv "HOME") "/" (symbol->string signal))])
    (test-runner:make-home! home)
    (call-with-output-file (file home ".config/tuna/init.ss")
      (lambda (p)
        (put-string p "(import (tuna))\n")
        (put-string p "(on-exit (lambda () (call-with-output-file (string-append (getenv \"HOME\") \"/exited\") (lambda (p) (write 'yes p)) 'replace)))\n")
        (put-string p "(call-with-output-file (string-append (getenv \"HOME\") \"/started\") (lambda (p) (write 'yes p)) 'replace)\n"))
      'replace)
    (let ([tuna (start-test:start (start-test:tuna) home '() '())])
      (test-runner:wait-until (lambda () (file-exists? (file home "started"))))
      (start-test:signal! tuna signal)
      (let-values ([(status output errors) (start-test:wait tuna)])
        (list status (file-exists? (file home "exited")))))))

(test "SIGTERM ends Tuna as exit does, running every exit action, as Emacs's kill-emacs does"
  (check-equal? '(0 #t) (ends-by 'term)))

(test "SIGHUP ends Tuna as exit does, running every exit action"
  (check-equal? '(0 #t) (ends-by 'hup)))
