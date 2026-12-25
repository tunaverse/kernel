(library (plugins process)
  (export set-output-folder! run-program run-program-apart run-program-showing-errors shell-quote)
  (import (chezscheme) (plugins files))

  ;; Chez's system keeps the exit status, which open-process-ports loses to
  ;; the collector, and it lets other threads collect while it waits; glibc
  ;; spawns the shell without copying the program's heap. The output goes through
  ;; a file because system gives the child no pipe.
  (define (run-program program arguments)
    (run 'run-program program arguments "2>&1"))

  (define (run-program-apart program arguments)
    (let ([errors (output-path)])
      (dynamic-wind
        void
        (lambda ()
          (let-values ([(status output) (run 'run-program-apart program arguments (format "2>~a" (shell-quote errors)))])
            (values status output (read-output errors))))
        (lambda () (delete-file errors #f)))))

  ;; Its standard error is the program's own, so what it shows there, such as its
  ;; progress, reaches the user as it happens.
  (define (run-program-showing-errors program arguments)
    (run 'run-program-showing-errors program arguments ""))

  (define (run who program arguments errors)
    (unless (string? program)
      (assertion-violation who "not a string" program))
    (unless (and (list? arguments) (for-all string? arguments))
      (assertion-violation who "not a list of strings" arguments))
    (let ([output (output-path)])
      (dynamic-wind
        void
        (lambda ()
          (let ([status (system (format "exec ~a~{ ~a~} </dev/null >~a ~a"
                                  (shell-quote program) (map shell-quote arguments)
                                  (shell-quote output) errors))])
            (values status (read-output output))))
        (lambda () (delete-file output #f)))))

  ;; A folder of the program's own, so no other user can place a file or a link
  ;; under the name the shell writes to.
  (define output-folder #f)

  (define (set-output-folder! folder) (set! output-folder folder))

  (define (output-path)
    (unless output-folder (assertion-violation 'run-program "no folder is set for a program's output"))
    (make-folders! output-folder)
    (format "~a/~a.out" output-folder (gensym->unique-string (gensym))))

  (define (shell-quote s)
    (call-with-string-output-port
      (lambda (p)
        (put-char p #\')
        (string-for-each
          (lambda (c) (if (char=? c #\') (put-string p "'\\''") (put-char p c)))
          s)
        (put-char p #\'))))

  (define (read-output path)
    (if (file-exists? path) (read-text-file path) "")))
