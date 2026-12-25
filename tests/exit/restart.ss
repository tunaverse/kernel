#!kernel
(import (kernel) (exit log))

(on-exit (lambda () (exit/log:note! "exit action")))

(define marker (string-append (getenv "HOME") "/restarted"))

(define c-open (begin (load-shared-object #f) (foreign-procedure "open" (string int) int)))
(define c-dup2 (foreign-procedure "dup2" (int int) int))
(define c-fcntl (foreign-procedure (__varargs_after 2) "fcntl" (int int int) int))
(define f-getfd 1)

;; A number this small program opens no other file at, and below macOS's
;; default limit of 256 descriptors, so a descriptor there after the
;; restart can only be the held file's.
(define held-descriptor 200)

(define (note-held-file!)
  (exit/log:note! (if (>= (c-fcntl held-descriptor f-getfd 0) 0) "held file open" "held file closed")))

(if (file-exists? marker)
    (begin
      (exit/log:note! (format "started again with ~s" (command-line-arguments)))
      (note-held-file!)
      (exit 3))
    (begin
      (call-with-output-file marker (lambda (p) (void)))
      (exit/log:note! (format "started with ~s" (command-line-arguments)))
      ;; Opened without O_CLOEXEC, as Chez opens its files, so only the
      ;; restart's own marking keeps it from the program started again.
      (let ([held (string-append (getenv "HOME") "/held-across-restart")])
        (call-with-output-file held (lambda (p) (void)))
        (c-dup2 (c-open held 0) held-descriptor))
      (note-held-file!)
      (restart)))
