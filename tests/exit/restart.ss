(import (tuna) (exit log))

(on-exit (lambda () (exit/log:note! "exit action")))

(define marker (string-append (getenv "HOME") "/restarted"))

(define held-name "held-across-restart")

(define c-open (begin (load-shared-object #f) (foreign-procedure "open" (string int) int)))
(define c-readlink (foreign-procedure "readlink" (string u8* size_t) ssize_t))

(define (holds-held-file?)
  (exists (lambda (descriptor)
            (let* ([target (make-bytevector 4096)]
                   [n (c-readlink (string-append "/proc/self/fd/" descriptor) target 4096)])
              (and (> n 0) (string=? held-name (path-last (utf8->string (bytevector-truncate! target n)))))))
          (directory-list "/proc/self/fd")))

(define (note-held-file!)
  (exit/log:note! (if (holds-held-file?) "held file open" "held file closed")))

(if (file-exists? marker)
    (begin
      (exit/log:note! (format "started again with ~s" (command-line-arguments)))
      (note-held-file!)
      (exit 3))
    (begin
      (call-with-output-file marker (lambda (p) (void)))
      (exit/log:note! (format "started with ~s" (command-line-arguments)))
      ;; Opened without O_CLOEXEC, as Chez opens its files, so only the
      ;; restart's own closing keeps it from the program started again.
      (let ([held (string-append (getenv "HOME") "/" held-name)])
        (call-with-output-file held (lambda (p) (void)))
        (c-open held 0))
      (note-held-file!)
      (restart)))
