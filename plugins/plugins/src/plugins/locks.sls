(library (plugins locks)
  (export lock-file! try-lock-file! unlock-file!)
  (import (chezscheme))

  ;; The descriptor is close-on-exec: git and builds run through system,
  ;; and a child holding an inherited lock would outlive a crashed Tuna.
  (define c-open (begin (load-shared-object #f) (foreign-procedure "open" (string int int) int)))
  ;; Waiting for another Tuna's build takes minutes, and a blocking foreign
  ;; call that is not collect-safe stops every thread at the next
  ;; collection.
  (define c-flock (foreign-procedure __collect_safe "flock" (int int) int))
  (define c-close (foreign-procedure "close" (int) int))
  (define c-errno-location (foreign-procedure "__errno_location" () uptr))

  (define o-rdwr 2)
  (define o-creat #o100)
  (define o-cloexec #o2000000)
  (define lock-sh 1)
  (define lock-ex 2)
  (define lock-nb 4)
  (define eintr 4)
  (define ewouldblock 11)

  (define (errno) (foreign-ref 'int (c-errno-location) 0))

  (define (operation mode)
    (case mode
      [(shared) lock-sh]
      [(exclusive) lock-ex]
      [else (assertion-violation 'lock-file! "not shared or exclusive" mode)]))

  (define (open-lock-file who path)
    (let ([fd (c-open path (fxior o-rdwr o-creat o-cloexec) #o644)])
      (when (fx< fd 0)
        (errorf who "cannot open the lock file ~a (errno ~a)" path (errno)))
      fd))

  (define (lock-file! path mode)
    (let ([fd (open-lock-file 'lock-file! path)] [op (operation mode)])
      (let retry ()
        (unless (fx= 0 (c-flock fd op))
          (let ([e (errno)])
            (if (fx= e eintr)
                (retry)
                (begin (c-close fd) (errorf 'lock-file! "cannot lock ~a (errno ~a)" path e))))))
      fd))

  (define (try-lock-file! path mode)
    (let ([fd (open-lock-file 'try-lock-file! path)] [op (fxior (operation mode) lock-nb)])
      (let retry ()
        (if (fx= 0 (c-flock fd op))
            fd
            (let ([e (errno)])
              (cond
                [(fx= e eintr) (retry)]
                [(fx= e ewouldblock) (c-close fd) #f]
                [else (c-close fd) (errorf 'try-lock-file! "cannot lock ~a (errno ~a)" path e)]))))))

  (define (unlock-file! fd) (c-close fd) (void)))
