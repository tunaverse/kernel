(library (plugins files)
  (export make-folders! runtime-folder
          read-text-file string-prefix? expand-home home-folders abbreviate-home normal-path import-spec-library)
  (import (chezscheme) (kernel program))

  ;; Another thread, or another process, may make the same folder at the same
  ;; moment.
  (define make-folders!
    (case-lambda
      [(path) (make-folders! path #o777)]
      [(path mode)
       (unless (or (string=? path "") (file-directory? path))
         (make-folders! (path-parent path) mode)
         (guard (c [(and (i/o-error? c) (file-directory? path)) (void)])
           (mkdir path mode)))]))

  (define c-getuid (begin (load-shared-object #f) (foreign-procedure "getuid" () unsigned-32)))

  ;; Without XDG_RUNTIME_DIR the folder is in /tmp, as tmux's is, and
  ;; NAME_TMPDIR moves it, as TMUX_TMPDIR does tmux's: macOS's TMPDIR is so
  ;; long that a held program's socket path in it would pass macOS's limit
  ;; of 103 bytes.
  (define (runtime-folder)
    (define (variable name)
      (let ([value (getenv name)]) (and value (fx> (string-length value) 0) value)))
    (string-append
      (or (variable "XDG_RUNTIME_DIR") (format "~a/~a-~a" (or (variable (program-variable "TMPDIR")) "/tmp") program-name (c-getuid)))
      "/" program-name))

  (define (read-text-file path)
    (call-with-port
      (open-file-input-port path (file-options) (buffer-mode block)
        (make-transcoder (utf-8-codec) (eol-style lf) (error-handling-mode replace)))
      (lambda (p)
        (let ([s (get-string-all p)])
          (if (eof-object? s) "" s)))))

  (define (string-prefix? prefix s)
    (let ([n (string-length prefix)])
      (and (fx<= n (string-length s)) (string=? prefix (substring s 0 n)))))

  (define (expand-home path home)
    (if (string-prefix? "~/" path)
        (string-append home (substring path 1 (string-length path)))
        path))

  (define c-realpath (foreign-procedure "realpath" (string u8*) uptr))

  (define (true-path path)
    (let ([buffer (make-bytevector 4096 0)])
      (and (not (eqv? (c-realpath path buffer) 0))
           (let end ([n 0])
             (if (fx= (bytevector-u8-ref buffer n) 0)
                 (utf8->string (bytevector-truncate! buffer n))
                 (end (fx+ n 1)))))))

  ;; The home folder resolved through symbolic links, which ~ stands for,
  ;; then as HOME gives it. A home of / is left alone, since every path
  ;; would start with ~.
  (define (home-folders home)
    (remp (lambda (folder) (member folder '(#f "/"))) (list (true-path home) home)))

  (define (abbreviate-home path homes)
    (let ([home (find (lambda (home) (or (string=? path home) (string-prefix? (string-append home "/") path))) homes)])
      (if home
          (string-append "~" (substring path (string-length home) (string-length path)))
          path)))

  (define (split-path path)
    (let loop ([chars (string->list path)] [part '()] [parts '()])
      (cond
        [(null? chars) (reverse (cons (list->string (reverse part)) parts))]
        [(char=? (car chars) #\/) (loop (cdr chars) '() (cons (list->string (reverse part)) parts))]
        [else (loop (cdr chars) (cons (car chars) part) parts)])))

  ;; Paths are compared as strings with the paths the lookup finds, which
  ;; are absolute and have no "." or ".." parts and no repeated "/".
  (define (normal-path path)
    (let loop ([parts (split-path (if (path-absolute? path)
                                      path
                                      (string-append (current-directory) "/" path)))]
               [kept '()])
      (cond
        [(null? parts)
         (if (null? kept)
             "/"
             (call-with-string-output-port
               (lambda (p) (for-each (lambda (part) (put-char p #\/) (put-string p part)) (reverse kept)))))]
        [(member (car parts) '("" ".")) (loop (cdr parts) kept)]
        [(string=? (car parts) "..") (loop (cdr parts) (if (null? kept) kept (cdr kept)))]
        [else (loop (cdr parts) (cons (car parts) kept))])))

  (define (import-spec-library spec)
    (cond
      [(not (and (pair? spec) (list? spec))) #f]
      [(memq (car spec) '(only except prefix rename add-prefix drop-prefix alias for library))
       (and (pair? (cdr spec)) (import-spec-library (cadr spec)))]
      [(for-all symbol? spec) spec]
      [(and (pair? (cdr spec)) (for-all symbol? (list-head spec (fx- (length spec) 1))))
       (list-head spec (fx- (length spec) 1))]
      [else #f])))
