#!kernel
(import (kernel) (test) (test-runner) (plugins) (plugins-test))

(define (lib-file name) (plugins-test:home-path ".config" "example" "lib" (string-append name ".sls")))
(define plugins-folder (plugins-test:home-path "src" "mine" "plugins"))
(define (raised form) (guard (c [(condition? c) c]) (plugins-test:at-repl form) #f))
(define (raised-text form)
  (let ([c (raised form)]) (and c (list (and (who-condition? c) (condition-who c)) (plugins-test:message c)))))

(define (write-plugin-module! id name forms)
  (plugins-test:write-module! (string-append plugins-folder "/" id "/src") name forms))

(plugins-test:write-lib-module! '(shadowed) '((define (where) "lib/")))
(write-plugin-module! "shadowed" '(shadowed) '((define (where) "the plugin")))
(write-plugin-module! "other" '(other) '((define (name) 'other)))
(plugins-test:write-module! (string-append plugins-folder "/other/tests/lib") '(other-test words) '((define (where) "the plugin's tests")))
(write-plugin-module! "command-line" '(command-line) '((define (where) "the plugin")))
(plugins-test:write-lib-module! '(kernel other) '((define (where) "lib/")))
(plugins-test:write-lib-module! '(kernel extra) '((define (where) "lib/")))
(plugins-test:write-lib-module! '(lang extra) '((define (where) "lib/")))
(plugins-test:write-lib-module! '(jobs-test words) '((define (where) "lib/")))
(plugins-test:write-lib-module! '(start) '((define (where) "lib/")))
(plugins-test:write-lib-module! '(plugins files) '((define (where) "lib/")))
(plugins-test:write-lib-module! '(test-runner) '((define (where) "lib/")))

(define start-reports
  (test-runner:reports-during
    (lambda ()
      (plugins-test:load-configuration!
        '((import (kernel)) (source mine (local "~/src/mine")) (use-plugin shadowed) (use-plugin command-line (source mine)))))))

(test "a module in lib/ that replaces a plugin's that a line names is reported when the configuration is read"
  (check-equal? (list (format "(shadowed) in lib/ replaces ~a/shadowed/src/shadowed.sls" plugins-folder))
    (map plugins-test:message start-reports)))

(test "a module is looked for in lib/, then in the plugins the sources give"
  (check-equal? "lib/" (plugins-test:at-repl '(begin (import (shadowed)) (shadowed:where))))
  (check-equal? 'other (plugins-test:at-repl '(begin (import (other)) (other:name))))
  (check-equal? "the plugin" (plugins-test:at-repl '(begin (import (command-line)) (command-line:where))))
  (check-equal? 'example (plugins:module-source '(plugins conditions))))

(test "a module in lib/ replaces any of Example's own plugins but start and plugins, which load before any line"
  (let ([own (string-append (path-parent (car (command-line))) "/plugins")])
    (check-equal? (list (string-append own "/start/src/start.sls")
                        (string-append own "/plugins/src/plugins/files.sls")
                        (lib-file "test-runner"))
      (map module-file '((start) (plugins files) (test-runner))))))

(test "in a test run a module (x-test ...) is looked for in lib/, then in the tests/lib/ of plugin x"
  (check-equal? "the plugin's tests" (plugins-test:at-repl '(begin (import (other-test words)) (other-test/words:where))))
  (check-equal? (plugins:module-source '(other)) (plugins:module-source '(other-test words)))
  (check-equal? "lib/" (plugins-test:at-repl '(begin (import (jobs-test words)) (jobs-test/words:where))))
  (check-equal? 'user (plugins:module-source '(jobs-test words))))

(test "Example's own names resolve only to Example's own libraries"
  (for-each
    (lambda (form) (check-equal? '(load-module! "not a module") (raised-text form)))
    '((import (kernel extra)) (import (only (kernel other) where)) (import (only (lang extra) where)))))

(test "names that would replace Chez's own are not module names"
  (check-equal? '((import "a module cannot be named (csv7 tools)") (import "a module cannot be named (r6rs)"))
    (map raised-text '((import (csv7 tools)) (import (r6rs))))))

(test "a module is named by its path under a library root, and an import gives its names with its prefix, parts joined by /"
  (plugins-test:write-lib-module! '(greet) '((define (text name) (string-append "Hello, " name "!")) (define (module-name) (this-module))))
  (plugins-test:write-lib-module! '(greet util) '((define (user-name) "Groucho")))
  (check-equal? '("Hello, Harpo!" (greet) "Groucho")
    (plugins-test:at-repl '(begin (import (greet) (greet util)) (list (greet:text "Harpo") (greet:module-name) (greet/util:user-name)))))
  (check-equal? (plugins:repl-owner) (plugins-test:at-repl '(current-owner))))

(test "every caller uses the definition in effect, and a procedure's name gives the same procedure each time, printed without its name"
  (plugins-test:at-repl '(define held greet:text))
  (check (plugins-test:at-repl '(eq? held greet:text)))
  (plugins-test:at-repl '(define greet:text (lambda (name) (string-append "Hi, " name))))
  (check-equal? '("Hi, Chico" "Hi, Chico") (plugins-test:at-repl '(list (held "Chico") (greet:text "Chico"))))
  (check-equal? -1 (plugins-test:at-repl '(procedure-arity-mask held)))
  (check-equal? "#<procedure>" (format "~s" (plugins-test:at-repl 'held))))

(test "outside a module, define-public is Chez's define"
  (plugins-test:at-repl '(define-public (outside) 'plain))
  (check-equal? 'plain (plugins-test:at-repl '(outside)))
  (check-equal? '(definition-changes "not a changeable procedure") (raised-text '(definition-changes outside))))

(test "a module whose body raises leaves the owner as it was, so the next change is the REPL's"
  (plugins-test:write-lib-module! '(boom) '((define (x) 1) (error 'boom "failed")))
  (check-equal? '(boom "failed") (raised-text '(import (boom))))
  (check-equal? (plugins:repl-owner) (plugins-test:at-repl '(current-owner)))
  (plugins-test:at-repl '(define greet/util:user-name (lambda () "Zeppo")))
  (check-equal? '(((repl) override) ((greet util) define)) (plugins-test:changes-of greet/util:user-name)))

(test "a define of a name an import earlier in the same form binds is an override, though the module has not run when the form is checked"
  (plugins-test:write-lib-module! '(fresh) '((define (y) 1)))
  (check-equal? 2 (plugins-test:at-repl '(begin (import (fresh)) (define fresh:y (lambda () 2)) (fresh:y)))))

(test "a module may define a name #!kernel provides; its own code means its definition, and other code sees it prefixed"
  (plugins-test:write-lib-module! '(lists)
    '((import (rename (only (chezscheme) map) (map chez:map)))
      (define (map f xs) (list 'mine))
      (define (twice xs) (map car xs))
      (define (both xs) (list (map car xs) (chez:map - xs)))))
  (check-equal? '((mine) (mine) (-1) ((mine) (-1 -2)))
    (plugins-test:at-repl '(begin (import (lists)) (list (lists:twice '(1)) (lists:map car '(1)) (map - '(1)) (lists:both '(1 2)))))))

(test "a module cannot define a keyword its own code uses"
  (plugins-test:write-lib-module! '(redefine) '((define (define x) x) (define (g) 1)))
  (let ([c (raised '(import (redefine)))])
    (check (syntax-violation? c))
    (check-equal? (list (lib-file "redefine") 4 10) (plugins-test:reported-position c))))

(plugins-test:write-lib-module! '(flags) '((define-syntax define-flag (syntax-rules () [(_ n) (define-public (n) #f)]))))
(plugins-test:write-lib-module! '(macros)
  '((import (flags))
    (define-syntax define-command (syntax-rules () [(_ (n . f) b ...) (define-public (n . f) b ...)]))
    (define-syntax define-point (syntax-rules () [(_ n) (define-record-type n (fields x))]))
    (define-syntax define-flag (syntax-rules () [(_ n) (flags:define-flag n)]))
    (define-syntax def-const (syntax-rules () [(_ n v) (define n v)]))
    (define-flag verbose)
    (define-command (hello) "hello")
    (define-point pt)
    (def-const limit 10)
    (define-public (greeting) "hi")
    (define-record-type entry (fields key))
    (define-values (low high) (values 1 9))
    (define (origin) (list (pt-x (make-pt 0)) limit))))
(plugins-test:at-repl '(import (macros)))

(test "define-public and macros on it export their names, Chez's definition forms export theirs at a module's top level, and a name a macro defines with them stays inside"
  (check-equal? '("hi" "hello" k (1 9) (0 10) #f)
    (plugins-test:at-repl '(list (macros:greeting) (macros:hello) (macros:entry-key (macros:make-entry 'k)) (list macros:low macros:high)
                             (macros:origin) (macros:verbose))))
  (plugins-test:at-repl '(define macros:hello (lambda () "hi")))
  (check-equal? '(((repl) override) ((macros) define)) (plugins-test:changes-of macros:hello))
  (for-each
    (lambda (name) (check (assertion-violation? (raised name))))
    '(macros:make-pt macros:limit)))

(test "a module's value cannot be defined again, an override is a procedure, and only a module's procedures are changeable"
  (check-equal? '(define "macros:low is (macros)'s definition and cannot be defined again") (raised-text '(define macros:low 2)))
  (check-equal? '(override-set! "not a procedure") (raised-text '(define macros:verbose 2)))
  (check-equal? '(advice-add! "not a changeable procedure")
    (raised-text '(advice-add! macros:make-entry (lambda (make . arguments) (apply make arguments))))))

(test "Chez's other definition forms cannot define a module's name again, and a changeable procedure's refusal says define overrides it"
  (check-equal?
    '((define-values "macros:low is (macros)'s definition and cannot be defined again")
      (define-values "macros:hello is (macros)'s changeable procedure; override it with define")
      (define-syntax "macros:define-command is (macros)'s definition and cannot be defined again")
      (define-record-type "macros:entry is (macros)'s definition and cannot be defined again")
      (define-record "macros:entry is (macros)'s definition and cannot be defined again")
      (alias "macros:high is (macros)'s definition and cannot be defined again")
      (define-syntax "macros:high is (macros)'s definition and cannot be defined again")
      (define-values "macros:low is (macros)'s definition and cannot be defined again"))
    (map raised-text
         '((define-values (macros:low) (values 2))
           (define-values (fresh-value macros:hello) (values 1 (lambda () "hi")))
           (define-syntax macros:define-command (syntax-rules () [(_) 1]))
           (define-record-type macros:entry (fields a))
           (define-record macros:entry (a))
           (alias macros:high car)
           (meta define-syntax macros:high (syntax-rules () [(_) 1]))
           (let () (define-values (macros:low) (values 7)) macros:low))))
  (check-equal? '(1 9 k #t "hi")
    (plugins-test:at-repl '(list macros:low macros:high (macros:entry-key (macros:make-entry 'k)) (macros:entry? (macros:make-entry 'k)) (macros:hello))))
  (check-equal? '(2 1) (plugins-test:at-repl '(begin (define-values (fresh-value macros-free) (values 2 1)) (list fresh-value macros-free)))))

(test "a define inside a body cannot define a module's name, so it changes no procedure for other callers"
  (let ([before (plugins-test:at-repl '(macros:hello))])
    (check-equal?
      '((define "macros:hello is (macros)'s changeable procedure; only a define at the top level overrides it")
        (define "macros:low is (macros)'s definition and cannot be defined again"))
      (map raised-text
           '((let () (define macros:hello (lambda () "local")) 0)
             (let () (define (macros:low) 7) 0))))
    (check-equal? before (plugins-test:at-repl '(macros:hello)))))

(test "an import that renames or prefixes cannot bind a module's name to anything else, and changes nothing"
  (check-equal?
    '((import "macros:low is (macros)'s definition and cannot be defined again")
      (import "macros:hello is (macros)'s changeable procedure; override it with define"))
    (map raised-text
         '((import (rename (only (chezscheme) car) (car macros:low)))
           (import (prefix (rename (only (chezscheme) car) (car hello)) macros:)))))
  (check-equal? '(1 #t 1)
    (plugins-test:at-repl '(begin (import (prefix (only (macros) macros:low) again-)) (import (rename (macros) (macros:low macros:low)))
                              (list macros:low (string? (macros:hello)) again-macros:low)))))

(test "a module's top-level define-record exports its names, as Chez's other definition forms do"
  (plugins-test:write-lib-module! '(records) '((define-record thing (a))))
  (plugins-test:at-repl '(import (records)))
  (check-equal? '(3 #t) (plugins-test:at-repl '(list (records:thing-a (records:make-thing 3)) (records:thing? (records:make-thing 4))))))

(test "a property needs the identifier it is keyed by"
  (plugins-test:write-lib-module! '(nodefiner) '((define (d) 1) (define-property d definer #t)))
  (let ([c (raised '(import (nodefiner)))])
    (check (syntax-violation? c))
    (check-equal? (list (lib-file "nodefiner") 4 20) (plugins-test:reported-position c))))

(test "a definition after an expression is refused, naming the module's file, whether the module is imported or compiled for an importer"
  (plugins-test:write-lib-module! '(late) '((display "") (define (f) 1)))
  (plugins-test:write-lib-module! '(useslate) '((import (late)) (define (g) (late:f))))
  (check-equal? (lib-file "late") (condition-who (raised '(import (late)))))
  (check-equal? (lib-file "late") (condition-who (raised '(import (useslate))))))

(test "a module's sleep pauses a thread's task and refuses to block the main thread, and a module may define its own sleep and exit"
  (plugins-test:write-lib-module! '(sleeper) '((define (nap) (sleep (make-time 'time-duration 0 0)) 'woke)))
  (plugins-test:write-lib-module! '(shadows) '((define (sleep seconds) (list 'slept seconds)) (define (exit) 'stayed) (define (both) (list (sleep 1) (exit)))))
  (plugins-test:at-repl '(import (sleeper)))
  (check-equal? '(returned (woke))
    (call-with-values (lambda () (join-task (fork-task (lambda (restore) (plugins-test:at-repl '(sleeper:nap)))))) list))
  (check-equal? "would block the main thread; pause a task instead" (plugins-test:raised-message (lambda () (plugins-test:at-repl '(sleeper:nap)))))
  (check-equal? '((slept 1) stayed) (plugins-test:at-repl '(begin (import (shadows)) (shadows:both)))))

(test "a module's own set! assigns its variable from any thread, and it exports a reader, since an assigned variable is not exported"
  (plugins-test:write-lib-module! '(assign) '((define %count 0) (define (count) %count) (define (bump!) (set! %count (+ %count 1)) %count)))
  (check-equal? '(1 2 2) (plugins-test:at-repl '(begin (import (assign)) (let* ([a (assign:bump!)] [b (assign:bump!)]) (list a b (assign:count))))))
  (join-task (fork-task (lambda (restore) (plugins-test:at-repl '(assign:bump!)))))
  (check-equal? 3 (plugins-test:at-repl '(assign:count))))

(plugins-test:write-lib-module! '(scoped)
  '((module helpers (twice) (define (twice x) (* 2 x)))
    (import helpers)
    (module counter (n bump!) (define n 0) (define (bump!) (set! n (+ n 1))))
    (import counter)
    (define (count) (bump!) n)
    (define (text) "scoped")
    (define-syntax define-thing
      (syntax-rules ()
        [(_ (name) body) (begin (define-public (name) body) (define-values () (values)))]))))
(plugins-test:at-repl '(import (scoped)))

(test "each module exports its prefix's %scope, and eval-in-module sees what a Chez module form in its body gives, not a variable such a form assigns"
  (check (memq 'scoped:%scope (library-exports '(scoped))))
  (check-equal? 8 (eval-in-module '(twice 4) '(scoped)))
  (check-equal? 1 (plugins-test:at-repl '(scoped:count)))
  (check-equal? "attempt to reference assigned hence unexported library variable"
    (guard (c [(syntax-violation? c) (condition-message c)]) (eval-in-module 'n '(scoped)))))

(test "eval-in-module's define of a module's procedure redefines it; a set! of it, or a define of a value or of syntax, raises and names the restart that applies it"
  (eval-in-module '(define (text) "assigned") '(scoped))
  (check-equal? "assigned" (plugins-test:at-repl '(scoped:text)))
  (check-equal? "attempt to assign immutable variable"
    (guard (c [(syntax-violation? c) (condition-message c)]) (eval-in-module '(set! text (lambda () "set")) '(scoped))))
  (check-equal? "assigned" (plugins-test:at-repl '(scoped:text)))
  (check-equal? '(((scoped) define)) (plugins-test:changes-of scoped:text))
  (check-equal? "fresh is a new value, not a procedure; restart Example to apply it"
    (plugins-test:raised-message (lambda () (eval-in-module '(define fresh 1) '(scoped)))))
  (check-equal? "the new value of text is not a procedure; restart Example to apply it"
    (plugins-test:raised-message (lambda () (eval-in-module '(define text 5) '(scoped)))))
  (check-equal? "twice is a value, syntax or import of module (scoped); restart Example to apply it"
    (plugins-test:raised-message (lambda () (eval-in-module '(define (twice x) (* 3 x)) '(scoped)))))
  (check-equal? "car is a value, syntax or import of module (scoped); restart Example to apply it"
    (plugins-test:raised-message (lambda () (eval-in-module '(define (car x) x) '(scoped)))))
  (check-equal? "define-syntax defines syntax, a record type or values; restart Example to apply it"
    (plugins-test:raised-message (lambda () (eval-in-module '(define-syntax y (syntax-rules () [(_) 1])) '(scoped)))))
  (check-equal? 8 (eval-in-module '(twice 4) '(scoped))))

(test "eval-in-module's define of a new name adds a procedure, which later forms in the module and procedures redefined after it call, and which the top level binds"
  (eval-in-module '(define (helper x) (list 'helper x)) '(scoped))
  (check-equal? '(helper 1) (eval-in-module '(helper 1) '(scoped)))
  (eval-in-module '(define (count-down n) (if (= n 0) 'done (count-down (- n 1)))) '(scoped))
  (check-equal? 'done (eval-in-module '(count-down 3) '(scoped)))
  (eval-in-module '(define (text) (helper "new")) '(scoped))
  (check-equal? '(helper "new") (plugins-test:at-repl '(scoped:text)))
  (eval-in-module '(define (helper x) (list 'again x)) '(scoped))
  (check-equal? '(again "new") (plugins-test:at-repl '(scoped:text)))
  (eval-in-module '(define shout (lambda (x) (string-append x "!"))) '(scoped))
  (check-equal? "hi!" (eval-in-module '(shout "hi") '(scoped)))
  (check-equal? '(again 2) (plugins-test:at-repl '(scoped:helper 2)))
  (check (memq 'scoped:helper (map car (module-definitions '(scoped)))))
  (check-equal? '(((scoped) define)) (plugins-test:changes-of (plugins-test:at-repl 'scoped:helper))))

(test "a form whose expansion only defines, such as a use of a macro built on define-public, adds what it defines"
  (eval-in-module '(define-thing (greeting) "hello") '(scoped))
  (check-equal? "hello" (eval-in-module '(greeting) '(scoped)))
  (check-equal? "hello" (plugins-test:at-repl '(scoped:greeting))))

(test "a begin's forms are evaluated in turn, so a begin of definitions defines each"
  (eval-in-module '(begin (define (pa) 1) (define (pb) 2)) '(scoped))
  (check-equal? '(1 2) (list (plugins-test:at-repl '(scoped:pa)) (plugins-test:at-repl '(scoped:pb))))
  (check-equal? 3 (eval-in-module '(begin (pa) (+ (pa) (pb))) '(scoped))))

(test "a definer form with a mistake raises the mistake, and a form that raises a syntax violation as it runs runs once"
  (check-equal? "invalid syntax"
    (plugins-test:raised-message (lambda () (eval-in-module '(define-thing (bad) (if)) '(scoped)))))
  (let ([runs 0])
    (check-equal? "ran"
      (plugins-test:raised-message
        (lambda ()
          (eval-in-module `(let () ((quote ,(lambda () (set! runs (+ runs 1))))) (syntax-violation 'probe "ran" 'x))
                          '(scoped)))))
    (check-equal? 1 runs)))

(test "eval-in-module names the module the code runs in, and refuses a module that is not loaded"
  (check-equal? '(scoped) (eval-in-module '(this-module) '(scoped)))
  (check-equal? '(eval-in-module "not a loaded module")
    (guard (c [#t (list (condition-who c) (plugins-test:message c))]) (eval-in-module '(text) '(never-loaded)))))

(test "a tool advises a name chosen at run time, through a procedure it takes from the module's scope, as its own change"
  (plugins-test:write-lib-module! '(tool)
    '((define %self (current-owner))
      (define (run module name proc)
        (call-as-owner %self (lambda () ((eval-in-module `(lambda (p) (advice-add! ,name p)) module) proc))))))
  (plugins-test:at-repl '(import (tool)))
  (plugins-test:at-repl '(tool:run '(scoped) 'text (lambda (text) (list (text)))))
  (check-equal? '((again "new")) (plugins-test:at-repl '(scoped:text)))
  (check-equal? '(((tool) advice) ((scoped) define)) (plugins-test:changes-of scoped:text)))

(test "a module cannot define %scope"
  (plugins-test:write-lib-module! '(rescope) '((define (%scope) 1)))
  (check-equal? "multiple definitions for %scope in body"
    (guard (c [(syntax-violation? c) (condition-message c)]) (plugins-test:at-repl '(import (rescope))))))

(define (local-line id) `(use-plugin ,(string->symbol id) (local ,(string-append plugins-folder "/" id))))

(define (files-missed thunk)
  (let ([said (open-output-string)])
    (parameterize ([import-notify #t] [console-output-port said]) (thunk))
    (let loop ([lines (open-input-string (get-output-string said))] [missed '()])
      (let ([line (get-line lines)])
        (cond
          [(eof-object? line) (reverse missed)]
          [(plugins-test:contains? line "did not find source file") (loop lines (cons line missed))]
          [else (loop lines missed)])))))

(test "a module is looked for only in the folders that hold its name, however many others there are"
  (for-each
    (lambda (id)
      (write-plugin-module! id (list (string->symbol id)) '((define (name) 'x)))
      (plugins-test:at-repl (local-line id)))
    '("near" "farther" "farthest"))
  (check-equal? '()
    (filter (lambda (line) (not (plugins-test:contains? line "/farthest/src/")))
      (files-missed (lambda () (plugins-test:at-repl '(import (farthest))))))))

(test "a module of the program replaced in lib/, then removed from it, is the program's again, though the replacement's object stays"
  (let* ([home (plugins-test:scenario "replaced")]
         [replacement (plugins-test:scenario-file home ".config" "example" "lib" "test-runner.sls")]
         [source-of (lambda ()
                      (let-values ([(status result errors)
                                    (plugins-test:start-scenario home '((import (kernel) (test-runner))) '((plugins:module-source '(test-runner))))])
                        (check-equal? 0 status)
                        result))])
    (plugins-test:write-file! replacement "#!kernel\n(plugin test-runner)\n(define (x) 1)\n")
    (check-equal? '(user) (source-of))
    (delete-file replacement)
    (check-equal? '(example) (source-of))))

(define (object-size name)
  (plugins-test:at-repl `(import (,name)))
  (let ([objects (cdr (assoc (path-parent (lib-file "any")) (library-directories)))])
    (call-with-port (open-file-input-port (format "~a/~a.so" objects name)) port-length)))

(test "a module that assigns its private state has an object about as large as one that does not"
  (define (module name body) (plugins-test:write-lib-module! (list name) `((define %a 1) (define (f) ,@body))))
  (module 'unassigned '(%a))
  (module 'assigned '((set! %a 2) %a))
  ;; Example keeps no object of a file written in the tick the compile began.
  (plugins-test:next-file-tick)
  (check (< (object-size 'assigned) (* 5/4 (object-size 'unassigned)))))
