#!kernel
(import (test) (plugins store) (plugins locks))

(define folder (string-append (getenv "HOME") "/entries/one"))

(define (fill! target)
  (mkdir target)
  (call-with-output-file (string-append target "/file") (lambda (p) (put-string p "filled"))))

(test "try-use-entry gives no lock for a folder that is not complete, and makes no lock file for it"
  (check-equal? #f (try-use-entry folder))
  (check-equal? #f (file-exists? (string-append folder ".lock"))))

(test "try-use-entry gives the shared use lock of a complete folder, which keeps a prune from deleting it"
  (unlock-file! (use-entry! 'test folder fill!))
  (let ([use (try-use-entry folder)])
    (check (fixnum? use))
    (check-equal? #f (prune-entry! folder))
    (check (file-exists? (string-append folder "/file")))
    (unlock-file! use)))

(test "try-use-entry never waits: while a prune holds the folder's use lock it gives no lock"
  (let ([pruning (lock-file! (string-append folder ".lock") 'exclusive)])
    (check-equal? #f (try-use-entry folder))
    (unlock-file! pruning)))

(test "prune-entry! calls its procedure with the folder while it holds both locks, and not when it cannot prune"
  (let ([use (try-use-entry folder)] [called '()])
    (check-equal? #f (prune-entry! folder (lambda (f) (set! called (cons f called)))))
    (check-equal? '() called)
    (unlock-file! use)
    (check-equal? #t
      (prune-entry! folder
        (lambda (f)
          (set! called (cons f called))
          (check-equal? #f (try-lock-file! (string-append f ".lock") 'shared))
          (check-equal? #f (try-lock-file! (string-append f ".build.lock") 'shared)))))
    (check-equal? (list folder) called)
    (check-equal? #f (file-exists? folder))
    (check-equal? #f (entry-built? folder))))

(define c-umask (foreign-procedure "umask" (int) int))
(define c-fcntl (foreign-procedure (__varargs_after 2) "fcntl" (int int int) int))
(define f-getfd 1)
(define fd-cloexec 1)

(test "a lock file is made with mode 644, its descriptor is close-on-exec, and a second try gets no lock"
  (let* ([path (string-append (getenv "HOME") "/entries/mode.lock")]
         [fd (let ([old (c-umask 0)])
               (dynamic-wind void (lambda () (lock-file! path 'exclusive)) (lambda () (c-umask old))))])
    (check-equal? #o644 (fxand #o777 (get-mode path)))
    (check-equal? fd-cloexec (fxand fd-cloexec (c-fcntl fd f-getfd 0)))
    (check-equal? #f (try-lock-file! path 'exclusive))
    (check-equal? #f (try-lock-file! path 'shared))
    (unlock-file! fd)
    (let ([again (try-lock-file! path 'exclusive)])
      (check (fixnum? again))
      (unlock-file! again))))
