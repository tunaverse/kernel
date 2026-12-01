(import (tuna) (test) (test-runner) (processes))

(define (run-tuna home arguments)
  (let-values ([(status output errors)
                (processes:run "timeout" (cons* "60" (car (command-line)) arguments) #f
                  (processes:options [directory home] [environment (test-runner:home-environment home)]
                                     [separate-stderr #t]))])
    (values status (utf8->string output) (utf8->string errors))))

(test "an ordinary start does not load test-runner"
  (let ([home (string-append (getenv "HOME") "/ordinary")])
    (test-runner:make-home! home)
    (call-with-output-file (string-append home "/.config/tuna/init.ss")
      (lambda (p)
        (put-string p "(import (tuna))\n(call-with-output-file (string-append (getenv \"HOME\") \"/seen\") (lambda (p) (write (and (member '(test-runner) (loaded-modules)) #t) p)) 'replace)\n(exit)\n"))
      'replace)
    (let-values ([(status output errors) (run-tuna home '())])
      (check-equal? 0 status)
      (check-equal? "" errors)
      (check-equal? #f (call-with-input-file (string-append home "/seen") read)))))
