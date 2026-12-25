#!kernel
(import (kernel) (test) (test-runner) (only (kernel tasks) call-reporting) (only (kernel conditions) condition-text))

;; Chez finds a module stale when its source is newer than its object, and
;; file times step with the kernel's clock tick, 1 to 10 ms, so a rewrite
;; in the tick of the last compile would look unchanged.
(define (next-file-tick)
  (suspend (lambda (resume) (fork-task (lambda (restore) (sleep (make-time 'time-duration 10000000 0)) (resume void))))))

(define (write-module! name text)
  (next-file-tick)
  (call-with-output-file (string-append (getenv "HOME") "/.config/example/lib/" name ".sls")
    (lambda (p) (put-string p text))
    'replace))

;; Each report is kept with the owner its advice ran as and the owner of
;; the task it was reported in.
(define (reports-during expected thunk)
  (let* ([reported '()]
         [keep (lambda (next c)
                 (set! reported (cons (list c (current-owner) (task-owner (current-task))) reported)))])
    (advice-add! report keep)
    (thunk)
    (test-runner:wait-until (lambda () (>= (length reported) expected)))
    (advice-remove! report keep)
    (reverse reported)))

(define (loads-during thunk)
  (let* ([loaded '()] [note (lambda (next instance) (set! loaded (cons instance loaded)) (next instance))])
    (advice-add! module-loaded note)
    (thunk)
    (advice-remove! module-loaded note)
    (reverse loaded)))

(test "advice on report sees each report, as the code that raised it"
  (let ([reported (reports-during 1 (lambda () (join-task (spawn-task (lambda (restore) (car 1))))))])
    (check-equal? 1 (length reported))
    (check (assertion-violation? (car (car reported))))
    (check-equal? (current-owner) (cadr (car reported)))))

(test "a report is made in a task of the module the raising code ran for"
  (load-module! '(report good))
  (let* ([good '(report good)]
         [reported (reports-during 1
                     (lambda ()
                       (join-task (call-as-owner good (lambda () (spawn-task (lambda (restore) (car '()))))))))])
    (check-equal? 1 (length reported))
    (check-equal? good (caddr (car reported)))))

(test "a raise in report's advice loses no condition: both are written"
  (let ([written (open-output-string)] [raising (lambda (next c) (car '()))])
    (advice-add! report raising)
    (parameterize ([console-error-port written])
      (call-reporting (lambda () (vector-ref (vector) 0))))
    (advice-remove! report raising)
    (check-equal? 2 (length (filter (lambda (c) (char=? c #\newline)) (string->list (get-output-string written)))))))

(test "report-warning reports a warning made of its who, its format string and the irritants"
  (let ([reported (reports-during 2
                    (lambda ()
                      (report-warning 'spell "~a is not a word; did you mean ~s?" "teh" "the")
                      (report-warning #f "~a words checked" 3)))])
    (check-equal? '(#t #t) (map (lambda (r) (warning-only? (car r))) reported))
    (check-equal? '("spell: teh is not a word; did you mean \"the\"?" "3 words checked")
      (map (lambda (r) (condition-text (car r))) reported))))

(test "report-warning's condition is warningf's: the format string is its message and the irritants are kept"
  (let ([c (car (car (reports-during 1 (lambda () (report-warning 'spell "~a is not a word" "teh")))))])
    (check-equal? '(#t spell "~a is not a word" ("teh"))
      (list (format-condition? c) (condition-who c) (condition-message c) (condition-irritants c)))))

(test "a raise in report's advice does not reach report-warning's caller: both are written"
  (let ([written (open-output-string)] [raising (lambda (next c) (car '()))])
    (advice-add! report raising)
    (parameterize ([console-error-port written])
      (report-warning 'spell "~a" "x"))
    (advice-remove! report raising)
    (check-equal? "! spell: x\n! car: () is not a pair\n" (get-output-string written))))

(test "report-warning refuses a who that is not a symbol, a string or #f, and a message that is not a string"
  (define (refused? c) (and (assertion-violation? c) (who-condition? c) (eq? 'report-warning (condition-who c))))
  (check-raises refused? (report-warning 1 "~a" 2))
  (check-raises refused? (report-warning 'spell 'wrong)))

(test "warning-only? is true of a warning that is not serious too"
  (check-equal? '(#t #f #f #f)
    (map warning-only? (list (make-warning) (condition (make-warning) (make-error)) (make-error) 'oops))))

(test "a module's body runs when it is imported, its imports first, whether or not the importer names them"
  (check-equal? '((report a) (report b)) (loads-during (lambda () (load-module! '(report b)))))
  (check-equal? '((report c) (report unused)) (loads-during (lambda () (load-module! '(report unused))))))

(test "a module whose body raises does not load, nor does its importer"
  (check-equal? '()
    (loads-during
      (lambda ()
        (check-raises assertion-violation? (load-module! '(report dict)))
        (check-raises error? (load-module! '(report uses-dict)))))))

(test "report-owner names the owner a report names, which advice on report that acts as its own owner cannot learn from current-owner"
  (check-equal? #f (report-owner))
  (load-module! '(report good))
  (let* ([seen '()] [adviser '(report adviser)]
         [note (lambda (next c)
                 (call-as-owner adviser (lambda () (set! seen (cons (list (report-owner) (current-owner)) seen)))))]
         [good '(report good)])
    (advice-add! report note)
    (join-task (call-as-owner good (lambda () (spawn-task (lambda (restore) (call-reporting (lambda () (car '()))))))))
    (call-reporting (lambda () (load-module! '(report broken))))
    (advice-remove! report note)
    (check-equal? (list (list good adviser)) (list (cadr seen)))
    (check-equal? (list '(report broken) adviser) (car seen))))

(test "a task a cancel ends is not reported, on the main thread or on another"
  (let ([reported (reports-during 0
                    (lambda ()
                      (let ([t (spawn-task (lambda (restore) (suspend (lambda (resume) (void)))))])
                        (join-task (spawn-task (lambda (restore) #t)))
                        (cancel-task t 'main)
                        (check-equal? 'cancelled (call-with-values (lambda () (join-task t)) (lambda (how detail) how))))
                      (let ([t (fork-task (lambda (restore) (let spin () (spin))))])
                        (cancel-task t 'thread)
                        (check-equal? 'cancelled (call-with-values (lambda () (join-task t)) (lambda (how detail) how))))
                      (join-task (spawn-task (lambda (restore) #t)))))])
    (check-equal? '() reported)))
