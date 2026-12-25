(library (plugins installs)
  (export
    delete-tree
    write-file-atomically!
    commits-equal?
    run-build!
    programs-start?
    ask-programs-again!
    program-c-compiler
    call-off-main
    source-extensions
    library-files
    library-file?
    strip-extension
    tuna-file?
    reserved-library-name?)
  (import (chezscheme) (plugins process) (plugins files) (plugins steps)
          (only (tuna) current-task fork-task join-task make-cancelled cancelled?))

  (define (delete-tree path)
    (cond
      [(file-directory? path #f)
       (for-each (lambda (entry) (delete-tree (string-append path "/" entry))) (directory-list path))
       (delete-directory path)]
      [(file-exists? path #f) (delete-file path)]))

  (define c-fsync (begin (load-shared-object #f) (foreign-procedure __collect_safe "fsync" (int) int)))
  (define c-readlink (foreign-procedure "readlink" (string u8* size_t) ssize_t))

  ;; A path that is a link, such as an init.ss kept with the user's
  ;; dotfiles, is written through to the file it names, so the link stays.
  (define (link-target path)
    (let loop ([path path] [hops 0])
      (if (and (fx< hops 40) (file-symbolic-link? path))
          (let* ([buffer (make-bytevector 4096)] [n (c-readlink path buffer 4096)])
            (if (fx<= n 0)
                path
                (let ([target (utf8->string (bytevector-truncate! buffer n))])
                  (loop (if (path-absolute? target) target (string-append (path-parent path) "/" target)) (fx+ hops 1)))))
          path)))

  ;; Each writer has a temporary of its own, since writers outside a lock
  ;; may write one path at once, and the text reaches the disk before the
  ;; rename does, so a crash leaves the old file or the new one.
  (define (write-file-atomically! path text)
    (let* ([path (link-target path)]
           [temporary (format "~a.~a.new" path (gensym->unique-string (gensym)))])
      (guard (c [#t (delete-file temporary #f) (raise c)])
        (call-with-port
          (open-file-output-port temporary (file-options no-fail) (buffer-mode block)
            (make-transcoder (utf-8-codec)))
          (lambda (p)
            (put-string p text)
            (flush-output-port p)
            (unless (fx= (c-fsync (port-file-descriptor p)) 0)
              (errorf 'write-file-atomically! "cannot write ~a to disk" path))))
        (rename-file temporary path))))

  (define (last-lines text n)
    (let loop ([lines '()] [p (open-string-input-port text)])
      (let ([line (get-line p)])
        (if (eof-object? line)
            (let ([kept (filter (lambda (line) (not (string=? line ""))) lines)])
              (reverse (if (fx> (length kept) n) (list-head kept n) kept)))
            (loop (cons line lines) p)))))

  (define (last-line text)
    (let ([lines (last-lines text 1)])
      (if (null? lines) "" (car lines))))

  ;; While an install runs the main thread waits for a build, so no git or
  ;; ssh in it may wait for an answer on Tuna's terminal: ssh reads the
  ;; terminal itself, not its input, and fails at once when its asking
  ;; program is told to be false.
  (define no-prompts '("GIT_TERMINAL_PROMPT=0" "SSH_ASKPASS=false" "SSH_ASKPASS_REQUIRE=force"))

  ;; A commit may be written abbreviated.
  (define (commits-equal? a b)
    (if (fx<= (string-length a) (string-length b))
        (string-prefix? a b)
        (string-prefix? b a)))

  (define (program-c-compiler program)
    (let ([given (getenv "CC")] [file (string-append (path-parent program) "/c-compiler")])
      (cond
        [(and given (not (string=? given ""))) given]
        [(file-exists? file) (call-with-input-file file get-line)]
        [else (errorf 'plugins:c-compiler "~a is missing; build Tuna with make exe" file)])))

  ;; The build runs in a process of its own, so one that crashes, loops,
  ;; exits or changes its directory leaves Tuna running. It is no part of a make that may
  ;; have started Tuna, so it must not join that make's job server; and a
  ;; makefile's $(SCHEME) is Tuna's own Chez. Its $(CC), unless the user
  ;; set CC, is the compiler Tuna was built with, since the cc first on
  ;; PATH may be one that cannot build for this system, as Nix's GCC on
  ;; macOS.
  (define programs-answer 'unasked)

  (define (ask-programs-again!) (set! programs-answer 'unasked))

  ;; system raises where no process can be made, and gives 127 where there
  ;; is no shell; neither is a build's own failure.
  (define (programs-start?)
    (when (eq? programs-answer 'unasked)
      (set! programs-answer
        (guard (c [(serious-condition? c) #f])
          (eqv? 0 (system "exit 0")))))
    programs-answer)

  ;; prepare! is called before a build that is about to run.
  (define run-build!
    (case-lambda
      [(who kind id root command program log) (run-build! who kind id root command program log void)]
      [(who kind id root command program log prepare!)
       (let ([command (or command
                          (if (file-exists? (string-append root "/build.ss"))
                              (list program "--script" "build.ss")
                              '()))])
         (unless (null? command)
           (unless (programs-start?)
             (errorf who "no program can be started to build ~a ~a" kind id))
           (prepare!)
           (call-with-install-step "Building" "Built" (format "~a" id)
             (lambda (step)
               (let-values ([(status output)
                             (run-program "/bin/sh"
                               (append (list "-c" "cd \"$1\" && shift && unset MAKEFLAGS MAKELEVEL MFLAGS && exec \"$@\"" "sh" root "env")
                                       no-prompts
                                       (list (string-append "CC=" (program-c-compiler program)) (string-append "SCHEME=" program))
                                       command))])
                 (make-folders! (path-parent log))
                 (call-with-output-file log
                   (lambda (p) (fprintf p "build of ~a, status ~a\n~a" root status output))
                   'append)
                 (unless (eqv? status 0)
                   (for-each (lambda (line) (install-step-note! step line)) (last-lines output 20))
                   (install-step-log-path! step log)
                   (errorf who "the build of ~a ~a failed with status ~a: ~a (output in ~a)"
                     kind id status (last-line output) log)))))))]))

  ;; Git and builds block, so a task runs them on a thread of its own and
  ;; pauses, and the main thread goes on. A cancel ends the waiting task
  ;; while the thread finishes, so what the thunk returns may be dropped: a
  ;; lock it takes is released inside it, unless it is one held until Tuna
  ;; exits. Code that cannot pause, such as code outside a task, waits.
  (define (call-off-main thunk)
    (if (not (current-task))
        (thunk)
        ;; The thread hands its raise over rather than raising, so it is
        ;; reported once, by the code that waited.
        (let ([t (fork-task
                   (lambda (restore)
                     (guard (c [(not (cancelled? c)) (lambda () (raise c))])
                       (call-with-values thunk (lambda results (lambda () (apply values results)))))))])
          (let-values ([(how detail) (join-task t)])
            (if (eq? how 'returned)
                ((car detail))
                (raise (make-cancelled how)))))))

  (define (source-extensions) (map car (library-extensions)))

  (define (strip-extension entry extensions)
    (exists (lambda (extension)
              (let ([n (string-length entry)] [m (string-length extension)])
                (and (fx> n m) (string=? (substring entry (fx- n m) n) extension)
                     (substring entry 0 (fx- n m)))))
            extensions))

  ;; A file that only a library includes, or a script, names no library;
  ;; one path under two extensions is one name. A linked folder is not
  ;; followed, since a link may lead back up.
  ;; .chezscheme.sls ends in .sls too, so longer extensions are tried first.
  (define (library-files root)
    (define extensions (sort (lambda (a b) (fx> (string-length a) (string-length b))) (source-extensions)))
    (let walk ([folder root] [prefix '()] [files '()])
      (fold-left
        (lambda (files entry)
          (let ([path (string-append folder "/" entry)])
            (cond
              [(string-prefix? "." entry) files]
              [(file-directory? path #f) (walk path (append prefix (list (string->symbol entry))) files)]
              [(strip-extension entry extensions)
               => (lambda (base)
                    (let ([name (append prefix (list (string->symbol base)))])
                      (if (and (not (assoc name files)) (library-file? path))
                          (cons (cons name path) files)
                          files)))]
              [else files])))
        files
        (if (file-directory? folder) (sort string<? (directory-list folder)) '()))))

  (define (tuna-file? path)
    (and (file-exists? path)
         (call-with-input-file path (lambda (p) (equal? (get-string-n p 6) "#!tuna")))))

  (define (read-word p)
    (let loop ([chars '()])
      (let ([c (peek-char p)])
        (if (or (eof-object? c) (char-whitespace? c) (memv c '(#\( #\) #\[ #\] #\;)))
            (list->string (reverse chars))
            (begin (read-char p) (loop (cons c chars)))))))

  (define (skip-block-comment p)
    (let loop ([depth 1])
      (let ([c (read-char p)])
        (cond
          [(eof-object? c) #f]
          [(and (char=? c #\|) (eqv? (peek-char p) #\#)) (read-char p) (or (fx= depth 1) (loop (fx- depth 1)))]
          [(and (char=? c #\#) (eqv? (peek-char p) #\|)) (read-char p) (loop (fx+ depth 1))]
          [else (loop depth)]))))

  ;; Chez's reader refuses #!tuna, so the start is read by hand. Chez's own
  ;; directives, such as #!r6rs, may come before the library form, and a
  ;; line starting #!/ or #!  makes the file a script.
  (define (library-file? path)
    (guard (c [(i/o-error? c) #f] [(i/o-decoding-error? c) #f])
      (call-with-input-file path
        (lambda (p)
          (let loop ()
            (let ([c (peek-char p)])
              (cond
                [(eof-object? c) #f]
                [(char-whitespace? c) (read-char p) (loop)]
                [(char=? c #\;) (get-line p) (loop)]
                [(memv c '(#\( #\[))
                 (read-char p)
                 (let skip ()
                   (let ([c (peek-char p)])
                     (if (and (char? c) (char-whitespace? c)) (begin (read-char p) (skip)) #f)))
                 (string=? (read-word p) "library")]
                [(char=? c #\#)
                 (read-char p)
                 (case (peek-char p)
                   [(#\|) (read-char p) (and (skip-block-comment p) (loop))]
                   [(#\!)
                    (read-char p)
                    (if (memv (peek-char p) '(#\/ #\space))
                        (begin (get-line p) (loop))
                        (if (member (read-word p) '("r6rs" "chezscheme" "fold-case" "no-fold-case"))
                            (loop)
                            #t))]
                   [else #f])]
                [else #f])))))))

  ;; Names Tuna, its start-up plugins, the libraries in its lib or Chez
  ;; itself answer for, or the owners' names, are never looked up in an
  ;; installed root, so a file holding one would be silently passed over.
  (define (reserved-library-name? name)
    (or (member name '((init) (repl) (ansi) (log) (progress) (srfi :215) (srfi :215 logging)))
        (memq (car name) '(tuna start plugins lang csv7 r6rs rnrs chezscheme scheme)))))
