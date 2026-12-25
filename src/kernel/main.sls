(library (kernel main)
  (export main)
  (import (except (chezscheme) exit) (prefix (only (chezscheme) exit) chez-) (lang loader)
          (kernel program) (kernel tasks) (kernel modules) (kernel settings))

  ;; The kernel reads only these; the rest of the command line is the
  ;; plugins'.
  (define (main program arguments own-directories)
    (cond
      [(equal? arguments '("--version"))
       (printf "~a ~a\n" program-name program-version)
       (chez-exit 0)]
      ;; A plugin's build runs where no scheme program may be installed,
      ;; and a library's makefile runs $(SCHEME) -q --script.
      [(script-arguments arguments) => (lambda (script) (apply (scheme-script) script))]
      [else
       (let-values ([(start-roots arguments) (start-roots program arguments)])
         (command-line (cons program arguments))
         (command-line-arguments arguments)
         (load-start-plugin start-roots own-directories))
       (run-main-loop)]))

  (define (script-arguments arguments)
    (let ([arguments (if (and (pair? arguments) (string=? (car arguments) "-q")) (cdr arguments) arguments)])
      (and (pair? arguments) (string=? (car arguments) "--script") (pair? (cdr arguments))
           (cdr arguments))))

  (define (string-prefix? prefix s)
    (let ([n (string-length prefix)])
      (and (fx<= n (string-length s)) (string=? prefix (substring s 0 n)))))

  (define (absolute path)
    (if (path-absolute? path) path (string-append (current-directory) "/" path)))

  (define (cache-root)
    (let ([cache (getenv "XDG_CACHE_HOME")] [home (getenv "HOME")])
      (cond
        [(and cache (> (string-length cache) 0)) (string-append (absolute cache) "/" program-name)]
        [home (string-append home "/.cache/" program-name)]
        [else (fprintf (console-error-port) "~a: HOME is not set\n" program-name) (chez-exit 1)])))

  ;; A shipped plugin's objects are the program's own, made by its build,
  ;; which a start only reads. Kept in the user's cache, they would be
  ;; loaded by every program of the user's, and by a process started while
  ;; another was still writing them, which fails. A folder given by --start=
  ;; may hold start.sls alone, as the shipped plugins still give what it
  ;; does not, or a module that shipped ones import, which compiles those
  ;; again. So each program keeps the objects of its starts with each folder
  ;; apart, the shipped plugins' included: until the plugin manager has
  ;; loaded, Chez loads an object newer than its source, so a shared object
  ;; would run whichever source compiled last.
  (define (start-roots program arguments)
    (let* ([flag "--start="]
           [folder (and (pair? arguments) (string-prefix? flag (car arguments))
                        (absolute (substring (car arguments) (string-length flag) (string-length (car arguments)))))]
           [cache (cache-root)]
           [install (path-parent program)]
           [apart (and folder (string-append cache "/start/" program-version install folder))]
           [plugins (string-append install "/plugins")]
           [objects (if folder (string-append apart "/shipped") (string-append install "/plugins-cache"))]
           [shipped (map (lambda (id) (cons (string-append plugins "/" id "/src") (string-append objects "/" id)))
                         (filter (lambda (id) (file-directory? (string-append plugins "/" id "/src")))
                                 (sort string<? (guard (c [(i/o-error? c) '()]) (directory-list plugins)))))])
      (if folder
          (values (cons (cons folder (string-append apart "/folder")) shipped) (cdr arguments))
          (values shipped arguments))))

  (define (load-start-plugin start-roots own-directories)
    (compile-file-message #f)
    (optimize-level 2)
    (install-module-lookup! own-directories start-roots)
    (install-loader!)
    ;; Modules are compiled within top-level forms, which are evaluated
    ;; without inspector information. A library's file is expanded in the
    ;; interaction environment, the top level, where a user may have defined
    ;; library or import as a variable, so it is expanded in a top level of
    ;; Chez's own.
    (compile-library-handler
      (let ([compile-library (compile-library-handler)]
            [chez-top-level (copy-environment (scheme-environment) #t)])
        (lambda (source object)
          (with-exception-handler
            (lambda (c)
              (if (positionless-syntax-error? c)
                  (raise (condition (make-who-condition source) c))
                  (raise-continuable c)))
            (lambda ()
              (call-with-module-settings
                (lambda ()
                  (parameterize ([interaction-environment chez-top-level])
                    (compile-library source object)))))))))
    (start-top-level!)
    ;; Imported at the top level, so the top level gets its compile-time
    ;; information as well as its body. Nothing would ever run after a
    ;; start module that failed to load.
    (spawn-kernel-task
      (lambda (restore)
        (guard (c [#t (report-safely c) (chez-exit 1)])
          (parameterize ([generate-inspector-information #f])
            (eval '(import (start)) (interaction-environment)))
          (when (null? (remq (current-task) (live-tasks)))
            (errorf 'start "left nothing to run, so ~a would wait for ever; it must call plugins/starting:run!" program-title))))))

  ;; Chez reports a definition after an expression on the program's expansion of
  ;; the definition, which has no position, so the file stands in as the
  ;; error's who. An error that has a who already, such as one from a file
  ;; compiled for this one, keeps it.
  (define (positionless-syntax-error? c)
    (and (syntax-violation? c)
         (not (who-condition? c))
         (not (syntax->annotation (syntax-violation-form c)))
         (not (syntax->annotation (syntax-violation-subform c))))))
