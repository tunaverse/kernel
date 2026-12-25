#!kernel
(import (kernel) (test) (test-runner) (plugins-test) (plugins locks))

;; A process of its own, whose lib/ holds the modules given.
(define (lib-file home name) (plugins-test:scenario-file home ".config" "example" "lib" name))

(define (write-lib! home name text) (plugins-test:write-file! (lib-file home name) text))

(define (saying name who) (plugins-test:module-text name `((define (who) ,who))))

(define (compiled home)
  (list-sort string<?
    (filter (lambda (file) (string=? (path-extension file) "so")) (plugins-test:files-under (plugins-test:scenario-file home ".cache")))))

(define (starts home imports results)
  (let-values ([(status result errors) (plugins-test:start-scenario home `((import (kernel) ,@imports)) results)])
    (check-equal? 0 status)
    (check-equal? "" errors)
    result))

(define (wait-for path) (test-runner:wait-until (lambda () (file-exists? path))))
(define (make! path) (call-with-output-file path (lambda (p) (void))))

;; Expands once the file go is there, having made the file waiting.
(define (waiting-macro name waiting go value)
  `(define-syntax ,name
     (lambda (x)
       (call-with-output-file ,waiting (lambda (p) (void)) 'replace)
       (let loop () (unless (file-exists? ,go) (loop)))
       #',value)))

(define (in home name) (plugins-test:scenario-file home name))

;; What the process started in the background found.
(define (found home)
  (let ([result (in home "found")])
    (test-runner:wait-until (lambda () (and (file-exists? result) (string? (plugins-test:read-file result)))))
    (call-with-input-file result read)))

(define (start-finding! home imports expression)
  (plugins-test:write-scenario-init! home
    `((import (kernel) ,@imports) (call-with-output-file ,(in home "found") (lambda (p) (write ,expression p))) (exit)))
  (plugins-test:start-scenario-in-background home #f))

;; Starts a process that is stopped in the middle of compiling slow.sls,
;; changes a file, and lets it go on.
(define (change-while-compiling! home change!)
  (let ([waiting (in home "waiting")] [go (in home "go")])
    (start-finding! home '((slow)) '(slow:who))
    (wait-for waiting)
    (change!)
    (make! go)
    (found home)))

(define (slow home who)
  (plugins-test:module-text 'slow
    `((include "part.ss") ,(waiting-macro 'wait (in home "waiting") (in home "go") who) (define (who) (list (wait) (part))))))

(define (part value) (format "(define (part) ~s)\n" value))

;; Any text with one has the length and the checksum of Chez's reader that
;; it has with the other in its place.
(define once "first 000000")
(define twice "other 138022")

(test "a file saved again while its first save compiles is compiled again at the next start, and so is a file it includes"
  (let ([home (plugins-test:scenario "source")])
    (write-lib! home "part.ss" (part once))
    (write-lib! home "slow.sls" (slow home once))
    (check-equal? (list once once) (change-while-compiling! home (lambda () (write-lib! home "slow.sls" (slow home twice)))))
    (check-equal? (list (list twice once)) (starts home '((slow)) '((slow:who)))))
  (let ([home (plugins-test:scenario "included")])
    (write-lib! home "part.ss" (part once))
    (write-lib! home "slow.sls" (slow home once))
    (check-equal? (list once once) (change-while-compiling! home (lambda () (write-lib! home "part.ss" (part twice)))))
    (check-equal? (list (list once twice)) (starts home '((slow)) '((slow:who))))))

(define (kept? home start)
  (let ([times (lambda () (map file-modification-time (compiled home)))])
    (start)
    (let ([before (times)])
      (start)
      (and (pair? before) (for-all time=? before (times))))))

(test "a module that holds nothing yet is kept, and so is what imports it"
  (let ([home (plugins-test:scenario "nothing")])
    (write-lib! home "high.sls" (plugins-test:module-text 'high '((import (low)) (define (who) "high"))))
    (for-each
      (lambda (text)
        (write-lib! home "low.sls" text)
        (check (kept? home (lambda () (check-equal? '("high") (starts home '((high)) '((high:who))))))))
      '("#!kernel\n(plugin low)\n" "#!kernel\n(plugin low)\n;; to be written\n"))))

;; What the home's Example says of imports that fail.
(define (complaint home imports)
  (let-values ([(status result errors) (plugins-test:start-scenario home `((import (kernel) ,@imports)) '())])
    errors))

(test "a module whose file is gone is not found, though its object is there"
  (let ([home (plugins-test:scenario "gone")])
    (write-lib! home "low.sls" (saying 'low "low"))
    (write-lib! home "high.sls" (plugins-test:module-text 'high '((import (low)) (define (who) (low:who)))))
    (check-equal? '("low") (starts home '((high)) '((high:who))))
    (delete-file (lib-file home "low.sls"))
    (check (plugins-test:contains? (complaint home '((high))) "library (low) not found"))))

;; Chez keeps a module's imports in no order, so many are broken.
(test "a broken module does not stop one that imported it through a macro and does no more"
  (let* ([home (plugins-test:scenario "no-more")] [names '(b0 b1 b2 b3 b4 b5 b6 b7 b8 b9)])
    (define (write-macro! imports)
      (write-lib! home "a.sls" (plugins-test:module-text 'a `((define-syntax used (syntax-rules () [(_) (let () (import ,@imports) "used")]))))))
    (for-each (lambda (name) (write-lib! home (format "~a.sls" name) (saying name "b"))) names)
    (write-macro! (map list names))
    (write-lib! home "high.sls" (plugins-test:module-text 'high '((import (a)) (define (who) (a:used)))))
    (check-equal? '("used") (starts home '((high)) '((high:who))))
    (write-macro! '((chezscheme)))
    (for-each (lambda (name) (write-lib! home (format "~a.sls" name) "#!kernel\n(define\n")) names)
    (check-equal? '("used") (starts home '((high)) '((high:who))))))

(test "a module that fails is tried once, however many need it, and leaves no file"
  (let ([home (plugins-test:scenario "fails")] [names '(m0 m1 m2 m3 m4 m5 m6 m7)])
    (define (write-low! failing)
      (write-lib! home "m0.sls"
        (plugins-test:module-text 'm0
          `((define-syntax tried
              (lambda (x)
                (call-with-output-file ,(in home "tried") (lambda (p) (write-char #\x p)) 'append)
                ,(if failing '(syntax-error x "refused") '#'"tried")))
            (define (who) (tried))))))
    (write-low! #f)
    (let loop ([names names])
      (when (pair? (cdr names))
        (write-lib! home (format "~a.sls" (cadr names)) (plugins-test:module-text (cadr names) `((import (,(car names))) (define (who) "high"))))
        (loop (cdr names))))
    (check-equal? '("high") (starts home '((m7)) '((m7:who))))
    (write-low! #t)
    (delete-file (in home "tried"))
    (check (plugins-test:contains? (complaint home '((m7))) "refused"))
    (check-equal? "x" (plugins-test:read-file (in home "tried")))
    (write-lib! home "m0.sls" "#!kernel\n(define\n")
    (check (plugins-test:contains? (complaint home '((m7))) "unexpected end-of-file"))
    (check-equal? '() (filter (lambda (file) (string=? (path-extension file) "new")) (plugins-test:files-under (plugins-test:scenario-file home ".cache"))))))

;; Chez has defined the library before it reads what follows it.
(test "a library whose file is broken after it is told of, though its importer was compiled before"
  (let ([home (plugins-test:scenario "after")] [text "(library (low) (export low) (import (chezscheme)) (define low 1))\n"])
    (write-lib! home "low.sls" text)
    (write-lib! home "high.sls" (plugins-test:module-text 'high '((import (low)) (define (who) low))))
    (check-equal? '(1) (starts home '((high)) '((high:who))))
    (write-lib! home "low.sls" (string-append text "(\n"))
    (check (plugins-test:contains? (complaint home '((high))) "unexpected end-of-file"))))

(test "a module that includes a file with no form in it is kept, and compiled again once the file holds one"
  (let ([home (plugins-test:scenario "empty")])
    (define (who) (car (starts home '((a)) '((a:who)))))
    (write-lib! home "a.sls" (plugins-test:module-text 'a '((define-syntax said (syntax-rules () [(_) "nothing"])) (define (who) (let () (include "part.ss") (said))))))
    (for-each
      (lambda (text)
        (write-lib! home "part.ss" text)
        (check-equal? "nothing" (who))
        (let ([time (file-modification-time (car (compiled home)))])
          (check-equal? "nothing" (who))
          (check (time=? time (file-modification-time (car (compiled home)))))))
      '("" ";; nothing yet\n"))
    (write-lib! home "part.ss" "(define-syntax said (syntax-rules () [(_) \"something\"]))\n")
    (check-equal? "something" (who))))

(test "an included file that gets its first form while the module compiles is compiled in at the next start"
  (let* ([home (plugins-test:scenario "filled")] [said (lambda (who) (format "(define-syntax said (syntax-rules () [(_) ~s]))\n" who))])
    (write-lib! home "part.ss" "")
    (write-lib! home "slow.sls"
      (plugins-test:module-text 'slow
        `((define-syntax said (syntax-rules () [(_) "nothing"]))
          (define (part) (include "part.ss") (said))
          ,(waiting-macro 'wait (in home "waiting") (in home "go") "slow")
          (define (who) (list (part) (wait))))))
    (check-equal? '("nothing" "slow") (change-while-compiling! home (lambda () (write-lib! home "part.ss" (said "something")))))
    (check-equal? '(("something" "slow")) (starts home '((slow)) '((slow:who))))))

(test "a file included twice, whose folder another takes the place of between the two, is compiled in again at the next start"
  (let* ([home (plugins-test:scenario "switched")]
         [write-part! (lambda (folder who) (write-lib! home (format "~a/part.ss" folder) (part who)))]
         [included (lambda (name) `(module (,name) (include "parts/part.ss") (define (,name) (part))))])
    (write-part! "parts" "old")
    (write-part! "others" "new")
    (write-lib! home "slow.sls"
      (plugins-test:module-text 'slow
        `(,(included 'one) ,(waiting-macro 'wait (in home "waiting") (in home "go") '(begin)) (wait) ,(included 'two)
          (define (who) (list (one) (two))))))
    (check-equal? '("old" "new")
      (change-while-compiling! home
        (lambda ()
          (rename-file (lib-file home "parts") (in home "gone"))
          (rename-file (lib-file home "others") (lib-file home "parts")))))
    (check-equal? '(("new" "new")) (starts home '((slow)) '((slow:who))))))

(test "a file replaced by an older one is compiled again, and one put back as it was is not compiled a second time"
  (let* ([home (plugins-test:scenario "older")] [file (lib-file home "a.sls")])
    (define (who) (car (starts home '((a)) '((a:who)))))
    (write-lib! home "a.sls" (saying 'a "new"))
    (check-equal? "new" (who))
    (write-lib! home "a.sls" (saying 'a "old"))
    (system (format "touch -t 200001010000 ~a" file))
    (check-equal? "old" (who))
    (let ([time (file-modification-time (car (compiled home)))])
      (system (format "touch ~a" file))
      (check-equal? "old" (who))
      (check (time=? time (file-modification-time (car (compiled home))))))))

(test "an object cut short, as by a crash of the system, is compiled again"
  (let ([home (plugins-test:scenario "cut")])
    (write-lib! home "a.sls" (saying 'a "whole"))
    (check-equal? '("whole") (starts home '((a)) '((a:who))))
    (let* ([object (car (compiled home))] [bytes (call-with-port (open-file-input-port object) get-bytevector-all)])
      (for-each
        (lambda (size)
          (call-with-port (open-file-output-port object (file-options no-fail)) (lambda (p) (put-bytevector p bytes 0 size)))
          (check-equal? '("whole") (starts home '((a)) '((a:who)))))
        (list 0 3 20 (- (bytevector-length bytes) 10))))))

(test "a process that has loaded a module's macros keeps the module it loaded, whatever another process compiles in its place"
  (let* ([home (plugins-test:scenario "replaced")] [waiting (in home "waiting")] [go (in home "go")])
    (define (low who)
      (format "(library (low) (export low m) (import (chezscheme)) (define (low) ~s) (define-syntax m (syntax-rules () [(_) (low)])))\n" who))
    (write-lib! home "low.sls" (low "first"))
    (check-equal? '("first") (starts home '((low)) '((m))))
    (write-lib! home "slow.sls" (plugins-test:module-text 'slow `((import (low)) ,(waiting-macro 'wait waiting go "slow") (define (who) (list (wait) (m))))))
    (start-finding! home '((slow)) '(slow:who))
    (wait-for waiting)
    (write-lib! home "low.sls" (low "second"))
    (check-equal? '("second") (starts home '((low)) '((m))))
    (make! go)
    (check-equal? '("slow" "first") (found home))
    (check-equal? '(("slow" "second")) (starts home '((slow)) '((slow:who))))))

(test "a process never waits for another's compile: with one in the middle of it, others compile the same module and different ones, and a start after them compiles nothing"
  (let* ([home (plugins-test:scenario "together")] [waiting (in home "waiting")] [go (in home "go")])
    (write-lib! home "low.sls" (saying 'low "low"))
    (write-lib! home "quick.sls" (plugins-test:module-text 'quick '((import (low)) (define (who) (list "quick" (low:who))))))
    (write-lib! home "slow.sls" (plugins-test:module-text 'slow `((import (low)) ,(waiting-macro 'wait waiting go "slow") (define (who) (list (wait) (low:who))))))
    (start-finding! home '((slow)) '(slow:who))
    (wait-for waiting)
    (check-equal? '(("quick" "low")) (starts home '((quick)) '((quick:who))))
    (make! go)
    (check-equal? '(("slow" "low")) (starts home '((slow)) '((slow:who))))
    (check-equal? '("slow" "low") (found home))
    (starts home '((slow) (quick)) '((slow:who)))
    (let ([times (map file-modification-time (compiled home))])
      (check-equal? '(("slow" "low") ("quick" "low")) (starts home '((slow) (quick)) '((slow:who) (quick:who))))
      (check (for-all time=? times (map file-modification-time (compiled home)))))))

(test "of two processes compiling one module at once, the first to finish keeps its own, so what it made of the module's importers stays good"
  (let* ([home (plugins-test:scenario "passed")] [waiting (in home "waiting")] [go (in home "go")])
    (define (times) (map file-modification-time (compiled home)))
    (write-lib! home "low.sls"
      (plugins-test:module-text 'low
        `((define-syntax wait
            (lambda (x)
              (unless (getenv "HURRIED")
                (call-with-output-file ,waiting (lambda (p) (void)) 'replace)
                (let loop () (unless (file-exists? ,go) (loop))))
              #'"low"))
          (define (who) (wait)))))
    (write-lib! home "high.sls" (plugins-test:module-text 'high '((import (low)) (define (who) (list "high" (low:who))))))
    (start-finding! home '((low)) '(low:who))
    (wait-for waiting)
    (let-values ([(status result errors)
                  (plugins-test:start-scenario home '((import (kernel) (high))) '((high:who)) #f '(("HURRIED" . "yes")))])
      (check-equal? '(("high" "low")) result))
    (let ([before (times)])
      (make! go)
      (check-equal? "low" (found home))
      (check-equal? '(("high" "low")) (starts home '((high)) '((high:who))))
      (check (for-all time=? before (times))))))

(test "Chez's maybe-compile-library, called by the user's code, compiles the file it is given when that is newer"
  (let* ([home (plugins-test:scenario "by-hand")] [source (in home "b.ss")] [object (in home "b.so")])
    (write-lib! home "a.sls" (saying 'a "a"))
    (plugins-test:write-file! source "(library (b) (export b) (import (chezscheme)) (define b 1))\n")
    (check-equal? '(#t #f)
      (starts home '((a))
        `((let ([compile! (lambda () (maybe-compile-library ,source ,object) (file-modification-time ,object))])
            (let* ([first (compile!)] [second (begin (system "sleep 0.05") (compile!))] [third (begin (system ,(format "touch ~a; sleep 0.05" source)) (compile!))])
              (time=? first second)))
          (time=? (file-modification-time ,object) (file-modification-time ,source)))))
    (check (time>? (file-modification-time object) (file-modification-time source)))))

(define (kept-library value version)
  (format "(library (low~a) (export low m) (import (chezscheme)) (define low ~s) (define-syntax m (syntax-rules () [(_) low])))\n" version value))

(test "a module that imports a library defined or compiled by the user's code is right then, each time, and at a start where the library comes from its file"
  (let* ([home (plugins-test:scenario "by-hand")] [source (in home "low.ss")] [compile `(compile-library ,source ,(in home "low.so"))])
    (define (check-by-hand! . forms)
      (do ([i 0 (+ i 1)]) ((= i 2))
        (let-values ([(status result errors) (plugins-test:start-scenario home `((import (kernel)) ,@forms (import (high))) '((high:who)))])
          (check-equal? '(("hand" "hand")) result)
          (check-equal? "" errors)))
      (check-equal? '(("file" "file")) (starts home '((high)) '((high:who)))))
    (write-lib! home "low.sls" (kept-library "file" ""))
    (write-lib! home "high.sls" (plugins-test:module-text 'high '((import (low)) (define (who) (list low (m))))))
    (plugins-test:write-file! source (kept-library "hand" ""))
    (check-by-hand! `(load-library ,source))
    (check-by-hand! '(import (low)) `(load-library ,source))
    (check-by-hand! compile)
    (check-by-hand! '(import (low)) compile)))

(test "a module compiled against what the user's code put in the place of Example's own compile is compiled again at the next start"
  (let* ([home (plugins-test:scenario "same-name")] [source (in home "low.ss")])
    (write-lib! home "low.sls" (kept-library "file" ""))
    (write-lib! home "high.sls" (plugins-test:module-text 'high '((import (low)) (define (who) (list low (m))))))
    (plugins-test:write-file! source (kept-library "hand" ""))
    (let-values ([(status result errors)
                  (plugins-test:start-scenario home
                    `((import (kernel) (low)) (compile-library ,source (library-object-filename '(low))) (import (high)))
                    '((high:who)))])
      (check-equal? '(("hand" "hand")) result))
    (check-equal? '(("file" "file")) (starts home '((high)) '((high:who))))))

(test "a module that imports a library whose name import reads as a word of its own is right at each start"
  (let ([home (plugins-test:scenario "words")])
    (write-lib! home "rename/low.sls" "(library (rename low) (export low) (import (chezscheme)) (define low \"low\"))\n")
    (write-lib! home "high.sls" "(library (high) (export high) (import (chezscheme) (library (rename low))) (define high low))\n")
    (check-equal? '("low") (starts home '((high)) '(high)))
    (check-equal? '("low") (starts home '((high)) '(high)))))

(test "a file that defines no library of its own name is told of at each start"
  (let ([home (plugins-test:scenario "misnamed")])
    (write-lib! home "low.sls" "(library (other) (export low) (import (chezscheme)) (define low 1))\n")
    (do ([i 0 (+ i 1)]) ((= i 2))
      (check (plugins-test:contains? (complaint home '((low))) "did not define library (low)")))))

(test "a module compiled against a library of the program that the user's code defined again is compiled again at the next start"
  (let ([home (plugins-test:scenario "program-library")])
    (write-lib! home "high.sls" (plugins-test:module-text 'high '((import (ansi)) (define (who) "high"))))
    (let-values ([(status result errors)
                  (plugins-test:start-scenario home
                    '((import (kernel)) (eval '(library (ansi) (export low) (import (chezscheme)) (define low 1))) (import (high)))
                    '((high:who)))])
      (check-equal? '("high") result))
    (check-equal? '("high") (starts home '((high)) '((high:who))))))

(test "with --start=, a module that imports one of the folder's is right after that one changes"
  (let* ([home (plugins-test:scenario "start-folder")] [bin (path-parent (car (command-line)))] [folder (in home "folder")] [found (in home "found")])
    (define (write-extra! value)
      (plugins-test:write-file! (string-append folder "/extra.sls") (plugins-test:module-text 'extra `((define-syntax m (syntax-rules () [(_) ,value]))))))
    (define (check-found! value)
      (when (file-exists? found) (delete-file found))
      (plugins-test:start-program-in-background bin home (list (string-append "--start=" folder)))
      (test-runner:wait-until (lambda () (and (file-exists? found) (string? (plugins-test:read-file found)))))
      (check-equal? value (call-with-input-file found read)))
    (let ([start (plugins-test:read-file (string-append bin "/plugins/start/src/start.sls"))])
      (plugins-test:write-file! (string-append folder "/start.sls")
        (string-append "#!example\n(plugin start)\n(import (extra))" (substring start (string-length "#!example\n(plugin start)") (string-length start)))))
    (write-lib! home "high.sls" (plugins-test:module-text 'high '((import (extra)) (define (who) (extra:m)))))
    (plugins-test:write-scenario-init! home
      `((import (kernel) (high)) (call-with-output-file ,found (lambda (p) (write (high:who) p))) (exit)))
    (for-each (lambda (value) (write-extra! value) (check-found! value) (check-found! value)) '("one" "two"))))

(test "a library given another version is no failure of a module that asks for none"
  (let ([home (plugins-test:scenario "version")])
    (write-lib! home "low.sls" (kept-library "one" " (1)"))
    (write-lib! home "high.sls" (plugins-test:module-text 'high '((import (low)) (define (who) (m)))))
    (check-equal? '("one") (starts home '((high)) '((high:who))))
    (write-lib! home "low.sls" (kept-library "two" " (2)"))
    (check-equal? '("two") (starts home '((high)) '((high:who))))))

(test "a file is compiled again when what its top level imports to define its library changes"
  (let ([home (plugins-test:scenario "top-level")])
    (define (write-maker! value)
      (write-lib! home "maker.sls"
        (plugins-test:forms-text
          `((library (maker) (export make) (import (chezscheme))
              (define-syntax make (syntax-rules () [(_ name made) (library name (export made) (import (chezscheme)) (define made ,value))])))))))
    (write-maker! "one")
    (write-lib! home "low.sls" "(import (maker))\n(make (low) low)\n")
    (check (kept? home (lambda () (check-equal? '("one") (starts home '((low)) '(low))))))
    (write-maker! "two")
    (check-equal? '("two") (starts home '((low)) '(low)))))

(test "a module is kept though the user has set how lists print"
  (let ([home (plugins-test:scenario "printing")])
    (write-lib! home "low.sls" (saying 'low "low"))
    (write-lib! home "high.sls" (plugins-test:module-text 'high '((import (low)) (define (who) (low:who)))))
    (check
      (kept? home
        (lambda ()
          (let-values ([(status result errors)
                        (plugins-test:start-scenario home '((import (kernel)) (print-length 1) (print-level 1) (import (high))) '((high:who)))])
            (check-equal? '("low") result)))))))

(define (occurrences part text)
  (let ([n (string-length part)])
    (let loop ([i 0] [count 0])
      (cond
        [(> (+ i n) (string-length text)) count]
        [(string=? part (substring text i (+ i n))) (loop (+ i n) (+ count 1))]
        [else (loop (+ i 1) count)]))))

(define slow-module
  (plugins-test:module-text 'slow '((define-syntax wait (lambda (x) (system "sleep 2.1") #''waited)) (define (who) (wait)))))

(define (times-told text)
  (occurrences "example: compiling modules that are new or changed, which is done once" text))

(test "a compile that lasts is told of once at a terminal, in the middle of it, but not by an install, which shows its steps, and a program that reads what Example prints gets nothing"
  (let ([home (plugins-test:scenario "long")])
    (define (change! . names)
      (for-each
        (lambda (name) (write-lib! home name (string-append (plugins-test:read-file (lib-file home name)) ";; changed\n")))
        names))
    (write-lib! home "slow.sls" slow-module)
    (for-each (lambda (name) (write-lib! home (string-append name ".sls") (saying (string->symbol name) name))) '("b" "c"))
    (check-equal? '("c") (starts home '((slow) (b) (c)) '((c:who))))
    (change! "slow.sls" "b.sls" "c.sls")
    (check-equal? 1 (times-told (plugins-test:terminal-text home '())))
    (change! "b.sls" "c.sls")
    (check-equal? 0 (times-told (plugins-test:terminal-text home '())))
    (change! "slow.sls" "b.sls")
    (check-equal? 0 (times-told (plugins-test:terminal-text home '("--install"))))
    (change! "slow.sls" "b.sls")
    (check-equal? '("c") (starts home '((slow) (b) (c)) '((c:who))))))

(test "a module mended while Example runs loads at the next import"
  (plugins-test:write-lib-module! '(mended) '((define-syntax refused (lambda (x) (syntax-error x "refused"))) (refused)))
  (check (plugins-test:raised-message (lambda () (plugins-test:at-repl '(import (mended))))))
  (plugins-test:write-lib-module! '(mended) '((define (who) "mended")))
  (plugins-test:at-repl '(import (mended)))
  (check-equal? "mended" (plugins-test:at-repl '(mended:who))))

(test "a process that has started says nothing at a terminal of what it compiles after"
  (let ([home (plugins-test:scenario "started")])
    (write-lib! home "slow.sls" slow-module)
    (write-lib! home "b.sls" (saying 'b "b"))
    (plugins-test:write-scenario-init! home
      '((import (kernel))
        (spawn-task (lambda (restore) (eval '(import (slow) (b)) (interaction-environment)) (display "loaded") (exit)))))
    (let ([text (plugins-test:terminal-text home '())])
      (check (plugins-test:contains? text "loaded"))
      (check-equal? 0 (times-told text)))))

(test "remove-unused! leaves alone the compiled code of another program that a process runs from, and deletes it once none does, with what a killed compile left"
  (let* ([home (plugins-test:scenario "in-use")] [go (in home "go")] [held (in home "held")]
         [other (plugins-test:scenario-file home ".cache" "example" "compiled" "another-program" "key")])
    (define (prune!) (starts home '((a) (plugins)) '((plugins:remove-unused!))))
    (write-lib! home "a.sls" (saying 'a "a"))
    (starts home '((a)) '((a:who)))
    (let* ([object (car (compiled home))] [left (string-append (path-parent (path-parent object)) "/new/left.new")])
      (plugins-test:write-file! (string-append other "/lib/a.so") "")
      (plugins-test:write-file! left "")
      (let ([holder (fork-task
                      (lambda (restore)
                        (let ([lock (try-lock-folder! other 'shared)])
                          (make! held)
                          (let loop () (unless (file-exists? go) (sleep (make-time 'time-duration 20000000 0)) (loop)))
                          (unlock-file! lock))))])
        (wait-for held)
        (prune!)
        (check (file-directory? other))
        (check (not (file-exists? left)))
        (make! go)
        (join-task holder))
      (prune!)
      (check (not (file-exists? (path-parent other))))
      (check (file-exists? object)))))

(test "remove-unused! leaves alone the compiled code of a process that runs, though its configuration is gone, and deletes it once that process has ended"
  (let* ([home (plugins-test:scenario "running")] [file (in home "other/init.ss")])
    (define (prune!) (starts home '((plugins)) '((plugins:remove-unused!))))
    (define (kept?) (exists (lambda (file) (string=? (path-last file) "a.so")) (compiled home)))
    (define (check-kept! waiting go)
      (plugins-test:write-file! file
        (plugins-test:forms-text
          `((import (kernel) (a))
            (call-with-output-file ,waiting (lambda (p) (void)))
            (let loop () (unless (file-exists? ,go) (loop)))
            (exit))))
      (plugins-test:start-program-in-background (path-parent (car (command-line))) home (list (string-append "--config=" file)))
      (wait-for waiting)
      (delete-file file)
      (prune!)
      (check (kept?))
      (make! go))
    (plugins-test:write-file! (in home "other/lib/a.sls") (saying 'a "a"))
    ;; The first compiles the module and the second finds it compiled.
    (check-kept! (in home "waiting 1") (in home "go 1"))
    (check-kept! (in home "waiting 2") (in home "go 2"))
    (test-runner:wait-until (lambda () (prune!) (not (kept?))))))
