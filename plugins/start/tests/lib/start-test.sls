#!tuna
(import (test-runner)
        (only (process) spawn-process process-options process-id process-stdin process-stdout process-stderr
              process-wait process-signal! process-kill! exit-status-code exit-status-signal environment-variables)
        (rename (only (chezscheme) fork-thread) (fork-thread chez:fork-thread)))

;; Reads and waits block where no stop reaches them, so Chez threads do
;; them rather than tasks, which exit would wait for; the mutex guards
;; what they hand over.
(define-record-type (%run %make-run %run?)
  (sealed #t)
  (fields process mutex (mutable output) (mutable errors) (mutable status)))

(define (tuna) (car (command-line)))

;; A binding of #f unsets the variable, as in test-runner's home
;; environment.
(define (%environment changes)
  (let loop ([changes changes] [seen '()] [added '()])
    (cond
      [(null? changes)
       (append (remp (lambda (binding) (member (car binding) seen)) (environment-variables)) (reverse added))]
      [(member (caar changes) seen) (loop (cdr changes) seen added)]
      [else (loop (cdr changes) (cons (caar changes) seen) (if (cdar changes) (cons (car changes) added) added))])))

;; The program runs as a user would run it, in a home test-runner made,
;; which holds the install's compiled plugins, so it compiles none of them.
(define (start program home arguments environment)
  (let* ([p (spawn-process program arguments
              (process-options
                [directory home]
                [environment (%environment (append environment (test-runner:home-environment home)))]
                [stdin 'pipe] [stdout 'pipe] [stderr 'pipe]))]
         [r (%make-run p (make-mutex) "" "" #f)])
    (let ([output (chez:fork-thread (lambda () (let ([text (%read-all (process-stdout p))]) (with-mutex (%run-mutex r) (%run-output-set! r text)))))]
          [errors (chez:fork-thread (lambda () (let ([text (%read-all (process-stderr p))]) (with-mutex (%run-mutex r) (%run-errors-set! r text)))))])
      (chez:fork-thread
        (lambda ()
          (let ([status (process-wait p)])
            (thread-join output)
            (thread-join errors)
            (with-mutex (%run-mutex r)
              (%run-status-set! r (or (exit-status-code status) (- (exit-status-signal status)))))))))
    r))

(define (%read-all port)
  (let ([bytes (get-bytevector-all port)])
    (close-port port)
    (if (eof-object? bytes) "" (utf8->string bytes))))

(define (send! r text)
  (let ([port (process-stdin (%run-process r))])
    (put-bytevector port (string->utf8 text))
    (flush-output-port port)))

(define (close-input! r) (close-port (process-stdin (%run-process r))))

;; A signal is named as chez-process names it, such as 'int or 'term.
(define (signal! r name) (process-signal! (%run-process r) name))

(define (pid r) (process-id (%run-process r)))

(define (ended? r) (with-mutex (%run-mutex r) (and (%run-status r) #t)))

;; A program that never ends is killed, so the test fails in its own
;; check rather than at the file's time limit.
(define (wait r)
  (guard (c [#t (process-kill! (%run-process r)) (raise c)])
    (test-runner:wait-until (lambda () (ended? r))))
  (with-mutex (%run-mutex r)
    (values (%run-status r) (%run-output r) (%run-errors r))))

;; With its standard input closed at once, as a program run from a script.
(define run
  (case-lambda
    [(home arguments) (run (tuna) home arguments '())]
    [(home arguments environment) (run (tuna) home arguments environment)]
    [(program home arguments environment)
     (let ([r (start program home arguments environment)])
       (close-input! r)
       (wait r))]))
