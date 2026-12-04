(library (plugins steps)
  (export
    call-showing-steps
    call-with-phase
    count-phase!
    note-phase!
    call-with-install-step
    install-step-note!
    install-step-log-path!
    install-line!
    install-summary!)
  (import (chezscheme) (progress) (only (ansi) tty?) (only (tuna) advice-add! advice-remove! report))

  ;; Steps show only in tuna --install and tuna --update, which bind it;
  ;; an install in a running Tuna shows nothing on its terminal.
  (define steps-output (make-thread-parameter #f))

  (define phase-step (make-thread-parameter #f))

  ;; A warning is not a failure, and passes on to be reported.
  (define (failure? c) (or (not (condition? c)) (serious-condition? c)))

  ;; A task on the main thread pauses by leaving its continuation, which
  ;; runs the winders that erase the region and end a step. So each is held
  ;; open by a thread of its own while thunk runs, and closed when thunk
  ;; returns or raises; a raise makes the held step fail.
  (define (call-held open thunk)
    (let ([mutex (make-mutex)] [changed (make-condition)] [state 'opening] [value #f] [raised? #f])
      (let ([thread
             (fork-thread
               (lambda ()
                 ;; A failed step has printed its own report, and a raise
                 ;; that ends a thread reaches no one.
                 (guard (c [#t (void)])
                   (open (lambda (v)
                           (with-mutex mutex
                             (set! value v)
                             (set! state 'open)
                             (condition-broadcast changed)
                             (let wait () (unless (eq? state 'closing) (condition-wait changed mutex) (wait))))
                           (when raised? (raise (make-error))))))
                 (with-mutex mutex
                   (set! state 'closed)
                   (condition-broadcast changed))))])
        (define (close! raise?)
          (with-mutex mutex
            (set! raised? raise?)
            (unless (eq? state 'closed) (set! state 'closing))
            (condition-broadcast changed))
          (thread-join thread))
        (with-mutex mutex
          (let wait () (when (eq? state 'opening) (condition-wait changed mutex) (wait))))
        (let ([results (guard (c [(failure? c) (close! #t) (raise c)])
                         (call-with-values (lambda () (thunk value)) list))])
          (close! #f)
          (apply values results)))))

  ;; While the region shows, Tuna's reports, which go straight to standard
  ;; error, are printed with the region erased.
  (define (call-showing-steps thunk)
    (let ([out (make-output)])
      (call-held
        (lambda (inside) (call-with-progress out (lambda () (inside #t))))
        (lambda (opened)
          (let ([advice (lambda (next c) (call-with-output-suspended out (lambda () (next c))))])
            (when (output-live? out) (advice-add! report advice))
            (let ([results (guard (c [(failure? c) (advice-remove! report advice) (raise c)])
                             (parameterize ([steps-output out])
                               (call-with-values thunk list)))])
              (advice-remove! report advice)
              (apply values results)))))))

  (define (call-with-phase verb done-verb subject thunk)
    (let ([out (steps-output)])
      (if out
          (call-held
            (lambda (inside) (call-with-step out verb done-verb subject inside))
            (lambda (step) (parameterize ([phase-step step]) (thunk))))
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
