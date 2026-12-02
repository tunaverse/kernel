(import (tuna) (test) (test-runner) (processes))

(define (file home name) (string-append home "/" name))

(define (ends-by signal)
  (let ([home (string-append (getenv "HOME") "/" (symbol->string signal))] [status #f])
    (test-runner:make-home! home)
    (call-with-output-file (file home ".config/tuna/init.ss")
      (lambda (p)
        (put-string p "(import (tuna))\n")
        (put-string p "(on-exit (lambda () (call-with-output-file (string-append (getenv \"HOME\") \"/exited\") (lambda (p) (write 'yes p)) 'replace)))\n")
        (put-string p "(call-with-output-file (string-append (getenv \"HOME\") \"/started\") (lambda (p) (write 'yes p)) 'replace)\n"))
      'replace)
    (let ([tuna (processes:start (car (command-line)) '() (lambda (bytes end) (void)) (lambda (s) (set! status s))
                  (processes:options [directory home] [environment (test-runner:home-environment home)]))])
      (test-runner:wait-until (lambda () (file-exists? (file home "started"))))
      (processes:signal! tuna signal)
      (test-runner:wait-until (lambda () status))
      (list status (file-exists? (file home "exited"))))))

(test "SIGTERM ends Tuna as exit does, running every exit action, as Emacs's kill-emacs does"
  (check-equal? '(0 #t) (ends-by 'term)))

(test "SIGHUP ends Tuna as exit does, running every exit action"
  (check-equal? '(0 #t) (ends-by 'hup)))
