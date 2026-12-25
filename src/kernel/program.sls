(library (kernel program)
  (export program-name program-title program-version program-variable
          kernel-address kernel-commit kernel-plugins
          shared-line? program-line? own-line? line-of)
  (import (chezscheme))

  ;; build.ss writes the files; a checkout not built yet has none, and tools
  ;; read its source too.
  (define-syntax built
    (lambda (x)
      (syntax-case x ()
        [(_ file unbuilt)
         (if (guard (c [#t #f]) (with-source-path 'include (syntax->datum #'file) file-exists?))
             #'(include file)
             #'unbuilt)])))

  (define facts (built "program.txt" '("example" "Example")))
  (define program-name (car facts))
  (define program-title (cadr facts))
  (define program-version (built "version.txt" "unbuilt"))
  (define origin (built "origin.txt" '(#f #f ())))
  (define kernel-address (car origin))
  (define kernel-commit (cadr origin))
  (define kernel-plugins (caddr origin))
  (define (program-variable name) (string-append (string-upcase program-name) "_" name))

  (define (names-language? line name)
    (let* ([start (string-append "#!" name)] [n (string-length start)])
      (and (string? line) (fx>= (string-length line) n) (string=? start (substring line 0 n))
           (or (fx= (string-length line) n) (char-whitespace? (string-ref line n))))))
  (define (shared-line? line) (names-language? line "kernel"))
  (define (program-line? line) (names-language? line program-name))
  (define (own-line? line) (or (shared-line? line) (program-line? line)))

  ;; The start of a file's first line, or #f where there is no file. A start
  ;; asks it of every plugin, and a buffered port allocates 24 KB for each.
  (define (line-of path)
    (and (file-exists? path)
         (let ([bytes (call-with-port (open-file-input-port path (file-options) (buffer-mode none))
                        (lambda (port) (get-bytevector-n port 64)))])
           (if (eof-object? bytes)
               ""
               (get-line (open-input-string (string-append (utf8->string bytes) "\n"))))))))
