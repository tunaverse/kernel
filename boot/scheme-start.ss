(import (chezscheme) (kernel main) (only (kernel) spawn-task load-module! report))

;; Empty in the program that compiles them.
(define-syntax carried-objects
  (lambda (x)
    (syntax-case x ()
      [(k file)
       (with-syntax ([objects (datum->syntax #'k
                                (if (file-exists? (syntax->datum #'file))
                                    (call-with-port (open-file-input-port (syntax->datum #'file)) fasl-read)
                                    '()))])
         #''objects)])))

(define carried (carried-objects "build/boot/carried"))

;; Runs in a task queued before the one in which main imports (start), so
;; what main sets up is in place. With --start=, main has taken the flag
;; off the command line, and start and what it imports compile from source.
;; Nothing would ever run after a start module that failed to load.
(define (run-carried! arguments)
  (when (and (pair? carried) (equal? (cdr (command-line)) arguments))
    (guard (c [#t (report c) (exit 1)])
      (for-each (lambda (object) (load-compiled-from-port (open-bytevector-input-port object))) carried)
      (load-module! '(start)))))

;; A boot file loads before Chez finishes starting, so it must not run the
;; program itself; Chez calls scheme-start once it has.
(suppress-greeting #t)
(scheme-start
  (lambda (program . arguments)
    (spawn-task (lambda (restore) (run-carried! arguments)))
    ;; The program's libraries and those in lib are all in the boot file, so none is
    ;; looked for on disk.
    (main program arguments '())))
