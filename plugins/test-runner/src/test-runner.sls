#!tuna
(import (plugins) (plugins files) (plugins installs) (plugins process)
        (rename (only (chezscheme) collect-request-handler) (collect-request-handler chez:collect-request-handler)))

(define %parallel 4)
(define %limit-seconds 120)

(define (run-paths paths)
  (unless (and (list? paths) (for-all string? paths))
    (assertion-violation 'test-runner:run-paths "not a list of strings" paths))
  (let ([found (map (lambda (path) (cons path (%path-files (%from-running path)))) paths)])
    (for-each
      (lambda (entry) (unless (cdr entry) (printf "FAIL ~a: not a test file or a folder\n" (car entry))))
      found)
    (let-values ([(skipped queue) (%partition-skipped (apply append (map (lambda (entry) (or (cdr entry) '())) found)))])
      (let* ([start (current-time 'time-monotonic)]
             [root (format "~a/tuna-test-~a" (%real-temporary-folder) (get-process-id))]
             [count 0]
             [failures '()]
             [skips '()]
             [files-skipped 0]
             [passed? (and (for-all (lambda (entry) (and (cdr entry) #t)) found)
                           (begin (delete-tree root) (%install-for (map normal-path queue) root)))])
        (for-each join
          (map (lambda (i)
                 (spawn-task
                   (lambda (restore)
                     (let loop ()
                       (unless (null? queue)
                         (let ([file (car queue)])
                           (set! queue (cdr queue))
                           (set! count (+ count 1))
                           (let ([home (format "~a/~a" root count)])
                             (let-values ([(failure reasons skipped-whole?) (%run-and-tell file home)])
                               (when failure
                                 (set! failures (cons (cons file failure) failures))
                                 (set! passed? #f))
                               (when skipped-whole? (set! files-skipped (+ files-skipped 1)))
                               (set! skips (append (map (lambda (reason) (cons file reason)) reasons) skips)))
                             ;; A program a test held outlives its Tuna, and ends
                             ;; once its data folder is gone.
                             (delete-tree home))
                           (loop)))))))
               (iota %parallel)))
        (delete-tree root)
        (%print-summary count (reverse failures) files-skipped (reverse skips) (%seconds-since start))
        (unless (null? skipped)
          (printf "~a ~a not run: ~a plugins that do not work on ~a\n" (length skipped)
            (if (= (length skipped) 1) "test file" "test files") (if (= (length skipped) 1) "it imports" "they import")
            plugins:system))
        passed?))))

;; A failure from early in a long run sits far above its end, which is
;; what a reader of a log sees first, so the end names every failed file
;; again.
(define (%print-summary count failures files-skipped skips seconds)
  (printf "~a ~a, ~a passed, ~a failed, ~a~,1f s\n" count (if (= count 1) "file" "files")
    (- count (length failures) files-skipped) (length failures)
    (if (null? skips) "" (format "~a skipped, " (length skips))) seconds)
  (for-each (lambda (failure) (printf "FAIL ~a: ~a\n" (car failure) (cdr failure))) failures)
  (for-each (lambda (skip) (printf "SKIP ~a: ~a\n" (car skip) (cdr skip))) skips)
  (flush-output-port (current-output-port)))

;; A test file that cannot run here, such as one whose program the machine
;; lacks, ends with automake's status for a skipped test, so the run counts
;; it apart from those that pass.
(define %skip-status 77)
(define %skip-prefix "skip: ")
(define %skipping? #f)

(define (skip-test name reason)
  (unless (string? name) (assertion-violation 'test-runner:skip-test "not a string" name))
  (unless (string? reason) (assertion-violation 'test-runner:skip-test "not a string" reason))
  (printf "~a~a: ~a\n" %skip-prefix name reason)
  (flush-output-port (current-output-port)))

(define (skip-file reason)
  (unless (string? reason) (assertion-violation 'test-runner:skip-file "not a string" reason))
  (printf "~a~a\n" %skip-prefix reason)
  (flush-output-port (current-output-port))
  (set! %skipping? #t)
  (exit %skip-status))

(define (%skip-reasons output)
  (let ([n (string-length %skip-prefix)])
    (let loop ([port (open-string-input-port output)] [reasons '()])
      (let ([line (get-line port)])
        (cond
          [(eof-object? line) (reverse reasons)]
          [(and (fx>= (string-length line) n) (string=? %skip-prefix (substring line 0 n)))
           (loop port (cons (substring line n (string-length line)) reasons))]
          [else (loop port reasons)])))))

(define (%seconds-since start)
  (let ([took (time-difference (current-time 'time-monotonic) start)])
    (+ (time-second took) (/ (time-nanosecond took) 1e9))))

;; Every test file's Tuna shares the runner's store and one compiled
;; folder per working tree, so what one compiles the next loads. They are
;; compiled first, once, by an install that also walks the test files.
(define %shared-folders #f)

(define (%install-for files root)
  (let* ([trees (fold-right (lambda (file trees) (let ([tree (%working-tree file)]) (if (member tree trees) trees (cons tree trees))))
                            '() files)]
         [configuration (string-append (path-parent (plugins:configuration-file)) "/tests/"
                          (number->string (equal-hash trees) 16) ".ss")])
    (set! %shared-folders
      (list (cons "TUNA_STORE" (or (%variable "TUNA_STORE") (plugins:store)))
            (cons "TUNA_COMPILED" (or (%variable "TUNA_COMPILED") (plugins:compiled-folder configuration)))))
    (let ([home (string-append root "/install")])
      (%run-script
        (string-append "set -e\n" (%home-script home #f)
          (format "printf '%s' ~a > ~a\n" (shell-quote (apply string-append (map %source-text trees)))
            (shell-quote (string-append home "/.config/tuna/init.ss")))))
      (let ([status
             (%run-script
               (format "cd ~a && exec env~{ -u ~a~}~{ ~a~} ~a --install~{ ~a~} >~a 2>&1\n"
                 (shell-quote home)
                 (map car (filter (lambda (entry) (not (cdr entry))) (home-environment home)))
                 (map (lambda (entry) (shell-quote (format "~a=~a" (car entry) (cdr entry))))
                      (filter cdr (home-environment home)))
                 (shell-quote (normal-path (car (command-line)))) (map shell-quote files)
                 (shell-quote (string-append root "/install.out"))))])
        (let ([output (if (file-exists? (string-append root "/install.out")) (read-text-file (string-append root "/install.out")) "")])
          (if (eqv? status 0)
              #t
              (begin
                (printf "FAIL install: exited with status ~a\n~a" status (%labelled "output" output))
                (%print-build-logs (string-append home "/.cache/tuna/builds"))
                (flush-output-port (current-output-port))
                #f)))))))

;; A failed build's error names only its last line, and its log is in the
;; install's home, which the run deletes.
(define (%print-build-logs folder)
  (when (file-directory? folder)
    (for-each
      (lambda (entry)
        (let ([path (string-append folder "/" entry)])
          (cond
            [(file-directory? path) (%print-build-logs path)]
            [(string=? (path-extension entry) "log") (display (%labelled path (read-text-file path)))])))
      (sort string<? (directory-list folder)))))

(define (%variable name)
  (let ([value (getenv name)]) (and value (> (string-length value) 0) value)))

;; The plugins/ folder of the working tree the running test file is in,
;; whose plugins the test run's source gives.
(define (plugins-folder)
  (let ([running (getprop 'test-runner 'file #f)])
    (unless running (assertion-violation 'test-runner:plugins-folder "no test file is running"))
    (string-append (%working-tree running) "/plugins")))

;; A file holding this Tuna's roots, for a Chez script a test starts to
;; find the libraries this Tuna uses.
(define (roots-file)
  (let ([file (string-append (getenv "HOME") "/library-directories.ss")])
    (call-with-output-file file (lambda (p) (write (library-directories) p)) 'replace)
    file))

;; The folder holding plugins/ above a test file: Tuna's own tests sit in
;; its tests/, a plugin's in plugins/NAME/tests/, and a test's own test
;; files deeper in either.
(define (%working-tree file)
  (let* ([tests (%tests-folder file)] [owner (path-parent tests)])
    (if (string=? (path-last (path-parent owner)) "plugins")
        (path-parent (path-parent owner))
        (let up ([folder owner])
          (cond
            [(member folder '("" "/")) owner]
            [(and (not (string=? (path-last folder) "plugins")) (file-directory? (string-append folder "/plugins"))) folder]
            [else (up (path-parent folder))])))))

(define (%source-line tree) `(source tuna (local ,tree)))

(define (%source-text tree) (format "~s\n" (%source-line tree)))

;; Whether a file's imports reach a plugin for another system is asked of
;; the plugins of the file's working tree, which the runner's own
;; configuration need not name, so the tree becomes a source here as it
;; does for the install.
(define (%partition-skipped files)
  (for-each
    (lambda (tree) (call-as-owner (plugins:repl-owner) (lambda () (plugins:eval-form (%source-line tree)))))
    (fold-right (lambda (file trees) (let ([tree (%working-tree file)]) (if (member tree trees) trees (cons tree trees))))
                '() (map normal-path files)))
  (partition (lambda (file) (plugins:skipped-by file (%lib-to-copy (normal-path file)))) files))

;; Files in folders under tests/ are run only by the tests that launch
;; them, so a path names a test file only when it sits directly in tests/.
(define (%path-files path)
  (cond
    [(file-regular? path) (and (%runnable? path) (list path))]
    [(not (file-directory? path)) #f]
    [(string=? (path-last (normal-path path)) "tests") (%test-files path)]
    [(file-directory? (string-append path "/tests")) (%test-files (string-append path "/tests"))]
    [else '()]))

(define (%runnable? path)
  (and (string=? (path-extension path) "ss")
       (string=? (path-last (path-parent (normal-path path))) "tests")))

(define (%test-files folder)
  (map (lambda (name) (string-append folder "/" name))
       (sort string<?
             (filter (lambda (name)
                       (let ([path (string-append folder "/" name)])
                         (and (file-regular? path) (%runnable? path))))
                     (directory-list folder)))))

(define (%run-and-tell file home)
  (let ([start (current-time 'time-monotonic)])
    (let-values ([(status errors output) (%launch (normal-path file) home)])
      (let* ([reasons (%skip-reasons output)]
             [skipped-whole? (and (eqv? status %skip-status) (string=? errors "") (pair? reasons))]
             [failure (cond
                        [skipped-whole? #f]
                        [(eq? status 'timed-out) (format "did not end within ~a s" %limit-seconds)]
                        [(not (eqv? status 0)) (format "exited with status ~a" status)]
                        [(not (string=? errors "")) "wrote to standard error"]
                        [else #f])])
        (cond
          [failure (printf "FAIL ~a: ~a\n~a~a" file failure (%labelled "standard error" errors) (%labelled "standard output" output))]
          [skipped-whole? (printf "skip ~a: ~a\n" file (car reasons))]
          [else (printf "ok ~a ~,1f s\n" file (%seconds-since start))])
        (flush-output-port (current-output-port))
        (values failure reasons skipped-whole?)))))

(define (%labelled label text)
  (if (string=? text "")
      ""
      (format "--- ~a\n~a~a" label text (if (%string-suffix? "\n" text) "" "\n"))))

(define (%string-suffix? suffix s)
  (let ([n (string-length suffix)] [m (string-length s)])
    (and (fx<= n m) (string=? suffix (substring s (fx- m n) m)))))

(define (run-file file home)
  (unless (string? file) (assertion-violation 'test-runner:run-file "not a string" file))
  (unless (string? home) (assertion-violation 'test-runner:run-file "not a string" home))
  (let ([file (normal-path (%from-running file))])
    (%check-test-file 'test-runner:run-file file)
    (let-values ([(status errors output) (%launch file (normal-path home))])
      (values status errors))))

;; A test file, or a file a test launches, is a .ss file in a tests folder,
;; whose parent names the file's owner.
(define (%check-test-file who file)
  (unless (file-regular? file) (assertion-violation who "no such file" file))
  (unless (and (string=? (path-extension file) "ss") (%tests-folder file))
    (assertion-violation who "not a .ss file in a tests folder" file)))

;; A test names the files it runs relative to its own folder, since its
;; working folder is its home.
(define (%from-running path)
  (let ([running (getprop 'test-runner 'file #f)])
    (if (or (path-absolute? path) (not running))
        path
        (string-append (path-parent running) "/" path))))

;; macOS's TMPDIR ends with a slash, and the homes made inside it are
;; compared with paths the plugin manager has made normal.
(define (%temporary-folder)
  (let ([folder (getenv "TMPDIR")])
    (if (and folder (> (string-length folder) 0)) (normal-path folder) "/tmp")))

;; Homes are made under TMPDIR's real path, since files names a visited
;; file by its real path, and macOS's TMPDIR is under /var, a link to
;; /private/var. A shell finds it, as a chdir here would move every
;; thread.
(define (%real-temporary-folder)
  (join
    (fork-task
      (lambda (restore)
        (let-values ([(to from errors pid)
                      (open-process-ports (format "cd ~a && pwd -P" (shell-quote (%temporary-folder))) (buffer-mode block)
                        (native-transcoder))])
          (close-port to)
          (let ([line (get-line from)])
            (close-port from)
            (close-port errors)
            (if (and (string? line) (> (string-length line) 0)) line (%temporary-folder))))))))

(define (%tests-folder file)
  (let loop ([folder (path-parent file)])
    (cond
      [(member folder '("" "/")) #f]
      [(string=? (path-last folder) "tests") folder]
      [else (loop (path-parent folder))])))

(define (%bin) (path-parent (normal-path (car (command-line)))))

;; A plugin's test modules are found where the plugin is, in a test run.
;; The kernel's tests use theirs as the user's lib/ modules, so those are
;; copied there.
(define (%lib-to-copy file)
  (let ([tests (%tests-folder file)])
    (and (not (%plugin-of (path-parent tests)))
         (string-append tests "/lib"))))

;; Tuna's own tree holds src/tuna.sls, so a checkout of it in a folder
;; named tuna would look like a plugin of that name; (tuna) is the
;; kernel's and never a plugin's.
(define (%plugin-of folder)
  (let ([name (path-last folder)])
    (and (not (string=? name "tuna"))
         (file-regular? (format "~a/src/~a.sls" folder name))
         (string->symbol name))))

;; Nothing of the user's that would change what a test does reaches the
;; program: no configuration, no saved data, no git settings; it shares
;; the run's store and compiled folder, and finds test modules as the
;; test that started it does.
(define (home-environment home)
  (unless (string? home) (assertion-violation 'test-runner:home-environment "not a string" home))
  `(("HOME" . ,home) ("TMPDIR" . ,(string-append home "/tmp")) ("GIT_CONFIG_NOSYSTEM" . "1")
    ("XDG_CONFIG_HOME" . #f) ("XDG_DATA_HOME" . #f) ("XDG_CACHE_HOME" . #f) ("TUNA_TESTS" . "1")
    ,@(or %shared-folders
          (map (lambda (name) (cons name (%variable name))) '("TUNA_STORE" "TUNA_COMPILED")))))

;; The sources of the running configuration, which a test's own Tuna
;; needs to find any plugin.
(define (%sources-text)
  (let ([file (plugins:configuration-file)])
    (if (file-exists? file)
        (apply string-append
          (map (lambda (form) (format "~s\n" form))
               (filter (lambda (form) (and (pair? form) (eq? (car form) 'source)))
                       (map (lambda (form) (if (annotation? form) (annotation-stripped form) form))
                            (plugins:file-forms file)))))
        "")))

(define make-home!
  (case-lambda
    [(home) (make-home! home #f)]
    [(home configuration)
     (unless (string? home) (assertion-violation 'test-runner:make-home! "not a string" home))
     (unless (or (not configuration) (string? configuration))
       (assertion-violation 'test-runner:make-home! "not a string" configuration))
     (let ([running (getprop 'test-runner 'file #f)] [home (normal-path home)])
       (unless running (assertion-violation 'test-runner:make-home! "no test file is running"))
       (let ([init (and configuration (normal-path (%from-running configuration)))] [sources (%sources-text)])
         (when (and init (not (file-regular? init)))
           (assertion-violation 'test-runner:make-home! "no such file" init))
         (%run-script
           (string-append
             (%home-script home (%lib-to-copy running))
             (if init
                 (format "cp ~a ~a\n" (shell-quote init) (shell-quote (string-append home "/.config/tuna/init.ss")))
                 (format ": > ~a\n" (shell-quote (string-append home "/.config/tuna/init.ss"))))))
         ;; After the copy's own forms, so the line numbers its reports
         ;; give are the file's.
         (call-with-output-file (string-append home "/.config/tuna/init.ss")
           (lambda (p) (put-string p sources))
           'append)
         (void)))]))

;; The install's compiled plugins are copied in, as a home's compiled
;; folder is its Tuna's own, so the Tuna under test compiles none of them.
(define (%home-script home lib)
  (let* ([bin (%bin)]
         [cache (string-append home "/.cache/tuna")]
         [q shell-quote])
    (string-append
      "set -e\n"
      (format "mkdir -p ~a ~a\n" (q (string-append home "/tmp")) (q (string-append home "/.config/tuna/lib")))
      (format "if [ ! -d ~a ]; then mkdir -p ~a; cp -R ~a ~a; fi\n"
        (q (string-append cache "/library")) (q cache)
        (q (string-append bin "/plugins-cache")) (q (string-append cache "/library")))
      (if (and lib (file-directory? lib))
          (format "cp -R ~a ~a\n" (q (string-append lib "/.")) (q (string-append home "/.config/tuna/lib/")))
          ""))))

;; macOS's system holds one lock from a command's start to its end, so
;; commands from several threads would run one at a time. The output,
;; errors merged in, ends once the shell and everything it started that
;; keeps it open have ended, so a script that leaves a program running
;; redirects its own output first. Chez's collector reaps the shell and
;; keeps no status, so the shell writes it to a file.
(define (%run-script script)
  (let ([status-file (string-append (%temporary-folder) "/tuna-status-" (gensym->unique-string (gensym)))])
    (join
      (fork-task
        (lambda (restore)
          (let-values ([(to from errors pid)
                        (open-process-ports
                          (format "exec 2>&1\n(\n~a\n)\necho $? > ~a\n" script (shell-quote status-file))
                          (buffer-mode block) (native-transcoder))])
            (close-port to)
            (close-port errors)
            (let ([output (get-string-all from)])
              (close-port from)
              (unless (eof-object? output) (put-string (console-error-port) output)))
            (let ([status (and (file-exists? status-file) (call-with-input-file status-file read))])
              (delete-file status-file #f)
              status)))))))

(define (%launch file home)
  (let* ([program (normal-path (car (command-line)))]
         [scratch (string-append (%temporary-folder) "/tuna-test-" (gensym->unique-string (gensym)))]
         [output (string-append scratch ".out")]
         [errors (string-append scratch ".err")]
         [timed-out (string-append scratch ".timed-out")]
         [q shell-quote]
         [status
          (%run-script
            (string-append
              (format "exec </dev/null >~a 2>~a\n" (q output) (q errors))
              (%home-script home (%lib-to-copy file))
              (format "[ -e ~a ] || printf '%s' ~a > ~a\n"
                (q (string-append home "/.config/tuna/init.ss")) (q (%source-text (%working-tree file)))
                (q (string-append home "/.config/tuna/init.ss")))
              (format "cd ~a\n" (q home))
              (time-limited-script
                (format "env~{ -u ~a~}~{ ~a~} ~a ~a"
                  (map car (filter (lambda (entry) (not (cdr entry))) (home-environment home)))
                  (map (lambda (entry) (q (format "~a=~a" (car entry) (cdr entry))))
                       (filter cdr (home-environment home)))
                  (q program) (q (string-append "--test-file=" file)))
                %limit-seconds timed-out)))])
    (let ([read-and-delete (lambda (path)
                             (let ([text (if (file-exists? path) (read-text-file path) "")])
                               (delete-file path #f)
                               text))]
          [timed-out? (file-exists? timed-out)])
      (delete-file timed-out #f)
      (let* ([errors (read-and-delete errors)] [output (read-and-delete output)])
        (values (if timed-out? 'timed-out status) errors output)))))

;; No session is made for the command, which macOS has no tool for, so
;; its processes are found by their parents when the time is up, and one
;; that has left the tree by then escapes. The watcher looks at the
;; command a tenth of a second at a time and ends by itself once it has
;; ended: a watcher told by a signal could take it between starting its
;; sleep and noting the sleep's pid, and then its sleep, or the watcher,
;; outlived the command. Each step allows for set -e, which the caller's
;; script may have set.
(define (time-limited-script command seconds marker)
  (unless (string? command) (assertion-violation 'test-runner:time-limited-script "not a string" command))
  (unless (and (fixnum? seconds) (fx> seconds 0)) (assertion-violation 'test-runner:time-limited-script "not a count of seconds" seconds))
  (unless (string? marker) (assertion-violation 'test-runner:time-limited-script "not a string" marker))
  (let ([marker (shell-quote marker)])
    (string-append
      "descendants() { ps -A -o pid= -o ppid= | awk -v root=\"$1\" '{ parent[$1] = $2 } END { n = 1; found[1] = root; for (i = 1; i <= n; i++) for (p in parent) if (parent[p] == found[i]) found[++n] = p; for (i = 2; i <= n; i++) print found[i] }'; }\n"
      command " &\n"
      "child=$!\n"
      (format "(exec 2>/dev/null; n=0; while kill -0 $child; do if [ $n -ge ~a ]; then : > ~a; all=\"$child $(descendants $child)\"; kill -TERM $all || :; sleep 10; kill -KILL $all || :; exit 0; fi; sleep 0.1; n=$((n + 1)); done) &\n"
        (* seconds 10) marker)
      "watcher=$!\n"
      "status=0; wait $child || status=$?\n"
      "wait $watcher || :\n"
      "exit $status\n")))

(define (evaluate-file file)
  (unless (string? file) (assertion-violation 'test-runner:evaluate-file "not a string" file))
  (let ([file (normal-path file)])
    (%check-test-file 'test-runner:evaluate-file file)
    (putprop 'test-runner 'file file)
    (call-as-owner (%owner-name file)
      (lambda () (spawn-task (lambda (restore) (%evaluate-forms file)))))))

;; Owners are named after the file, so a test's own names, such as
;; (repl), are not the file's.
(define (%owner-name file)
  (let* ([tests (%tests-folder file)]
         [plugin (or (%plugin-of (path-parent tests)) 'tuna)])
    (let loop ([path (path-root file)] [parts '()])
      (if (string=? path tests)
          `(test-file ,plugin ,@parts)
          (loop (path-parent path) (cons (string->symbol (path-last path)) parts))))))

;; exit unwinds every task, and runs the after-thunks of paused ones, so a
;; file that exits before its last form, itself or through a key it
;; presses, is caught here; a task's winders also run at each pause. A
;; cancel that reaches the top of a form ends the file as a raise does.
(define (%evaluate-forms file)
  (let ([finished? #f] [at 0])
    (define (fail) (set! finished? #t) (exit 1))
    (dynamic-wind
      void
      (lambda ()
        (guard (c [#t (report c) (fail)])
          (for-each
            (lambda (form)
              (set! at (+ at 1))
              (plugins:call-reporting form (lambda () (plugins:eval-form form)) fail))
            (plugins:call-reporting #f (lambda () (plugins:file-forms file)) fail)))
        (set! finished? #t))
      (lambda ()
        (unless (or finished? %skipping? (memq (task-state (current-task)) '(paused woken)))
          (report (condition (make-error)
                    (make-message-condition (format "~a ended by exit at form ~a" file at)))))))
    (exit 0)))

(define (join task)
  (unless (task? task) (assertion-violation 'test-runner:join "not a task" task))
  (let-values ([(how detail) (join-task task)])
    (case how
      [(returned) (apply values detail)]
      [(raised) (raise detail)]
      [(cancelled) (raise (make-cancelled detail))]
      [else (raise (make-cancelled how))])))

(define (%wait done? fail)
  (let ([deadline (add-duration (current-time 'time-monotonic) (make-time 'time-duration 0 30))])
    (let loop ()
      (unless (done?)
        (when (time>? (current-time 'time-monotonic) deadline) (fail))
        (suspend
          (lambda (resume)
            (fork-task
              (lambda (restore)
                (sleep (make-time 'time-duration 10000000 0))
                (resume void)))))
        (loop)))))

(define wait-until
  (case-lambda
    [(done?) (wait-until done? #f)]
    [(done? describe)
     (unless (procedure? done?) (assertion-violation 'test-runner:wait-until "not a procedure" done?))
     (unless (or (not describe) (procedure? describe))
       (assertion-violation 'test-runner:wait-until "not a procedure" describe))
     (%wait done?
       (lambda ()
         (if describe
             (errorf 'test-runner:wait-until "~s did not hold within 30 s; last seen: ~s" done? (describe))
             (errorf 'test-runner:wait-until "~s did not hold within 30 s" done?))))]))

(define (wait-for-value expected thunk)
  (unless (procedure? thunk) (assertion-violation 'test-runner:wait-for-value "not a procedure" thunk))
  (let ([last #f])
    (%wait (lambda () (set! last (thunk)) (equal? expected last))
      (lambda ()
        (errorf 'test-runner:wait-for-value "expected ~s within 30 s; last value: ~s" expected last)))))

;; The advice is its caller's, a test file or a test module the file
;; calls, which loads after every plugin, so it sits outside every
;; plugin's advice on report: a plugin's advice never sees a report caught
;; here. Threads report too, so the list is kept under a mutex. Not a
;; dynamic-wind, whose after-thunk would run at each pause of the test's
;; task. A warning is not caught, so the code that raised it goes on.
(define reports-during
  (case-lambda
    [(thunk) (reports-during thunk 0)]
    [(thunk count)
     (unless (procedure? thunk) (assertion-violation 'test-runner:reports-during "not a procedure" thunk))
     (unless (and (fixnum? count) (fx>= count 0)) (assertion-violation 'test-runner:reports-during "not a count" count))
     (let* ([mutex (make-mutex)] [reported '()]
            [keep (lambda (next c) (with-mutex mutex (set! reported (cons c reported))))]
            [caught (lambda () (with-mutex mutex (reverse reported)))])
       (advice-add! report keep)
       (guard (c [(not (warning-only? c)) (advice-remove! report keep) (raise c)])
         (thunk)
         (wait-until (lambda () (>= (length (caught)) count)) (lambda () (map %shown (caught)))))
       (advice-remove! report keep)
       (caught))]))

(define (raised-with who message)
  (unless (symbol? who) (assertion-violation 'test-runner:raised-with "not a symbol" who))
  (unless (string? message) (assertion-violation 'test-runner:raised-with "not a string" message))
  (lambda (c)
    (and (who-condition? c) (eq? who (condition-who c))
         (message-condition? c) (string=? message (condition-message c)))))

;; The echo area shows a report's message, then its irritants, so a
;; refusal the user is told in a sentence has none.
(define (%shown c)
  (cons* (and (who-condition? c) (condition-who c)) (if (message-condition? c) (condition-message c) c)
         (if (irritants-condition? c) (condition-irritants c) '())))

(define (shown-reports-during thunk) (map %shown (reports-during thunk)))

;; collect refuses while another thread runs, as a job's or saved data's
;; writer does; a rendezvous pauses them first.
(define (collect-garbage)
  (parameterize ([chez:collect-request-handler (lambda () (collect (collect-maximum-generation)))])
    (collect-rendezvous)))

;; A task spawned now runs after the tasks queued before it, and the
;; resume it queues while the caller is paused runs only once their batch
;; has ended.
(define (wait-for-batch)
  (suspend (lambda (resume) (spawn-task (lambda (restore) (resume void))))))

(define %main-thread (get-thread-id))
(define %self (current-owner))
(define %running (box #f))

(define (%note-running next)
  (set-box! %running (current-task))
  (next))

;; Only tick, which runs in the task the main thread is running, can name
;; that task to another thread. tick is advised only for files that ask,
;; since the advice runs at every tick.
(define (running-task-canceller)
  (unless (eqv? (get-thread-id) %main-thread)
    (assertion-violation 'test-runner:running-task-canceller "not on the main thread"))
  (call-as-owner %self (lambda () (advice-add! tick %note-running)))
  (rec cancel!
    (case-lambda
      [() (cancel! #f)]
      [(spared)
       (unless (or (not spared) (task? spared))
         (assertion-violation 'test-runner:running-task-canceller "not a task" spared))
       (let ([t (if (eqv? (get-thread-id) %main-thread) (current-task) (unbox %running))])
         (and t (not (eq? t spared)) (eq? (task-state t) 'running)
              (begin (cancel-task t) t)))])))
