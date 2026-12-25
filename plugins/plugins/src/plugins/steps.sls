(library (plugins steps)
  (export
    call-showing-steps
    showing-steps?
    stop-showing-steps!
    call-with-phase
    count-phase!
    note-phase!
    call-with-install-step
    install-step-note!
    install-step-log-path!
    install-line!
    install-summary!)
  (import (chezscheme) (progress) (only (ansi) tty?) (only (kernel) advice-add! advice-remove! report))

  ;; Steps show only in --install and --update, which bind it;
  ;; an install in a running process shows nothing on its terminal.
  (define steps-output (make-thread-parameter #f))

  (define phase-step (make-thread-parameter #f))

  (define showing #f)

  (define (showing-steps?) (and showing #t))

  ;; A warning is not a failure, and passes on to be reported.
  (define (failure? c) (or (not (condition? c)) (serious-condition? c)))

  ;; A task on the main thread pauses by leaving its continuation, which
  ;; would end a step or the region held open by a dynamic extent; so they
  ;; are started and ended by call. A stop or an exit ends the install
  ;; without returning, so the region is also erased as the program exits.
  (define (call-showing-steps thunk)
    (let ([out (make-output)])
      (start-progress! out)
      ;; The program's reports go straight to standard error, so they are printed
      ;; with the region erased.
      (let ([advice (and (output-live? out)
                         (lambda (next c) (call-with-output-suspended out (lambda () (next c)))))])
        (when advice (advice-add! report advice))
        (set! showing (cons out advice))
        (call-with-values
          (lambda () (parameterize ([steps-output out]) (thunk)))
          (lambda results
            (stop-showing-steps!)
            (apply values results))))))

  (define (stop-showing-steps!)
    (let ([shown showing])
      (when shown
        (set! showing #f)
        (when (cdr shown) (advice-remove! report (cdr shown)))
        (stop-progress! (car shown)))))

  (define (call-with-phase verb done-verb subject thunk)
    (let ([out (steps-output)])
      (if out
          (let ([step (start-step out verb done-verb subject)])
            (call-with-values
              (lambda ()
                (guard (c [(failure? c) (fail-step! step c) (raise c)])
                  (parameterize ([phase-step step]) (thunk))))
              (lambda results
                (finish-step! step)
                (apply values results))))
          (thunk))))

  (define (count-phase! done total)
    (let ([step (phase-step)])
      (when step (step-count! step done (max done total)))))

  (define (note-phase! text)
    (let ([step (phase-step)])
      (when step (step-note! step text))))

  ;; Only for work that never pauses on the main thread, such as git and
  ;; builds on threads of their own; work that pauses there is a phase.
  (define (call-with-install-step verb done-verb subject proc)
    (let ([out (steps-output)])
      (if out
          (call-with-step out verb done-verb subject proc)
          (proc #f))))

  (define (install-step-note! step text)
    (when step (step-note! step text)))

  (define (install-step-log-path! step path)
    (when step (step-log-path! step path)))

  ;; Standard output goes above the region only when it is the same
  ;; terminal.
  (define (install-line! text)
    (let ([out (steps-output)])
      (if (and out (output-live? out) (tty? 1))
          (output-line! out text)
          (let ([port (current-output-port)])
            (put-string port text)
            (newline port)
            (flush-output-port port)))))

  (define (install-summary! verb text seconds)
    (let ([out (steps-output)])
      (when out (output-summary! out verb text seconds)))))
