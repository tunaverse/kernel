(library (plugins locks)
  (export lock-file! try-lock-file! try-lock-folder! unlock-file!)
  (import (chezscheme) (plugins system))

  ;; The descriptor is close-on-exec from the open on: git and builds run
  ;; through system on other threads, and a child holding an inherited
  ;; lock would outlive a crashed process. Chez's own file ports never set it.
  ;; open's mode is a variadic argument, which Apple's arm64 passes where a
  ;; fixed one would not be read.
  (define c-open (begin (load-shared-object #f) (foreign-procedure (__varargs_after 2) __errno "open" (string int int) int)))
  ;; Waiting for another process's build takes minutes, and a blocking foreign
  ;; call that is not collect-safe stops every thread at the next
  ;; collection.
  (define c-flock (foreign-procedure __collect_safe __errno "flock" (int int) int))
  (define c-close (foreign-procedure "close" (int) int))

  (define o-rdwr 2)
  (define lock-sh 1)
  (define lock-ex 2)
  (define lock-nb 4)
  (define eintr 4)
  (define-values (o-creat o-cloexec ewouldblock)
    (apply values
      (system-value '((linux #o100 #o2000000 11) (macos #x200 #x1000000 35)))))

  (define (operation mode)
    (case mode
      [(shared) lock-sh]
      [(exclusive) lock-ex]
      [else (assertion-violation 'lock-file! "not shared or exclusive" mode)]))

  (define file-flags (fxior o-rdwr o-creat o-cloexec))

  (define (open-lock-file who path flags)
    (let-values ([(fd errno) (c-open path flags #o644)])
      (when (fx< fd 0)
        (errorf who "cannot open the lock file ~a (errno ~a)" path errno))
      fd))

  (define (lock-file! path mode)
    (let ([fd (open-lock-file 'lock-file! path file-flags)] [op (operation mode)])
      (let retry ()
        (let-values ([(result errno) (c-flock fd op)])
          (unless (fx= result 0)
            (if (fx= errno eintr)
                (retry)
                (begin (c-close fd) (errorf 'lock-file! "cannot lock ~a (errno ~a)" path errno))))))
      fd))

  (define (try-lock-file! path mode) (try-lock! path file-flags mode))

  ;; The folder is locked itself, which writes nothing.
  (define (try-lock-folder! path mode) (try-lock! path o-cloexec mode))

  (define (try-lock! path flags mode)
    (let ([fd (open-lock-file 'try-lock-file! path flags)] [op (fxior (operation mode) lock-nb)])
      (let retry ()
        (let-values ([(result errno) (c-flock fd op)])
          (cond
            [(fx= result 0) fd]
            [(fx= errno eintr) (retry)]
            [(fx= errno ewouldblock) (c-close fd) #f]
            [else (c-close fd) (errorf 'try-lock-file! "cannot lock ~a (errno ~a)" path errno)])))))

  (define (unlock-file! fd) (c-close fd) (void)))
