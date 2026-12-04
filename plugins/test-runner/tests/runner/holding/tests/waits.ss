(import (tuna) (test) (test-runner) (processes))

;; ps prints nothing for a process that is gone.
(define (running? pid)
  (let-values ([(status output errors) (processes:run "ps" (list "-o" "pid=" "-p" (number->string pid)))])
    (exists char-numeric? (string->list (utf8->string output)))))

(test "the program the other file held, and its holder, end while this file still runs"
  (let ([file (getenv "HELD_PIDS")])
    (test-runner:wait-until (lambda () (file-exists? file)))
    (let ([pids (call-with-input-file file read)])
      (test-runner:wait-until (lambda () (not (exists running? pids)))))))
