#!tuna
(import (test-runner)
        (only (process) spawn-process process-options process-stdout process-stderr process-wait process-signal!
              process-kill! exit-status-code exit-status-signal environment-variables)
        (rename (only (chezscheme) fork-thread) (fork-thread chez:fork-thread)))

;; Reads and waits block where no stop reaches them, so Chez threads do
;; them rather than tasks, which exit would wait for; the mutex guards
;; what they hand over.
(define-record-type (%run %make-run %run?)
  (sealed #t)
  (fields process mutex (mutable output) (mutable errors) (mutable status)))

;; A binding of #f unsets the variable, as in test-runner's home
;; environment.
(define (%environment changes)
  (let loop ([changes changes] [seen '()] [added '()])
    (cond
      [(null? changes)
       (append (remp (lambda (binding) (member (car binding) seen)) (environment-variables)) (reverse added))]
      [(member (caar changes) seen) (loop (cdr changes) seen added)]
      [else (loop (cdr changes) (cons (caar changes) seen) (if (cdar changes) (cons (car changes) added) added))])))

;; This Tuna's program, in a home test-runner made, with no standard input.
(define (start home arguments)
  (let* ([p (spawn-process (car (command-line)) arguments
              (process-options
                [directory home]
                [environment (%environment (test-runner:home-environment home))]
                [stdin 'null] [stdout 'pipe] [stderr 'pipe]))]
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

;; A signal is named as chez-process names it, such as 'term or 'hup.
(define (signal! r name) (process-signal! (%run-process r) name))

;; A program that never ends is killed, so the test fails in its own
;; check rather than at the file's time limit.
(define (wait r)
  (guard (c [#t (process-kill! (%run-process r)) (raise c)])
    (test-runner:wait-until (lambda () (with-mutex (%run-mutex r) (%run-status r)))))
  (with-mutex (%run-mutex r)
    (values (%run-status r) (%run-output r) (%run-errors r))))

(define (run home arguments) (wait (start home arguments)))
