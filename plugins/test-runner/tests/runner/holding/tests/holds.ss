(import (tuna) (test-runner) (processes))

(define p (processes:start "sleep" '("600") (lambda (bytes end) (void)) (lambda (status) (void))
            (processes:options [held (processes:held-mode wait)])))
(test-runner:wait-until (lambda () (processes:pid p)))

(let ([file (getenv "HELD_PIDS")]
      [holder (let-values ([(status output errors)
                            (processes:run "ps" (list "-o" "ppid=" "-p" (number->string (processes:pid p))))])
                (read (open-string-input-port (utf8->string output))))])
  (call-with-output-file (string-append file ".new")
    (lambda (o) (write (list (processes:pid p) holder) o)))
  (rename-file (string-append file ".new") file))
