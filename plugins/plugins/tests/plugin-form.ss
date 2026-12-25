#!kernel
(import (test) (test-runner) (plugins) (plugins scripts) (plugins-test))

(define (run-text text path)
  (let ([next (script-reader text path)])
    (let loop ()
      (let ([form (next)])
        (unless (eof-object? form)
          (call-as-owner (plugins:repl-owner) (lambda () (plugins:eval-form form)))
          (loop))))))

(define (raised text)
  (let ([path (plugins-test:home-path "text.ss")])
    (plugins-test:write-file! path text)
    (guard (c [(not (cancelled? c)) (list (condition-message c) (cddr* (plugins-test:reported-position c)))])
      (run-text text path)
      #f)))

(define (reported-text c)
  (let-values ([(port text) (open-string-output-port)])
    (parameterize ([console-error-port port]) (report c))
    (let ([text (text)]) (substring text 2 (- (string-length text) 1)))))

(define (cddr* position) (and position (cdr position)))

(define value plugins-test:at-repl)

(define (file-raises name text)
  (let ([path (plugins-test:home-path ".config" "example" "lib" (format "~a.sls" name))])
    (plugins-test:write-file! path text)
    (guard (c [(not (cancelled? c)) (list (condition-message c) (cddr* (plugins-test:reported-position c)))])
      (value `(import (,name)))
      #f)))

(define (exports name) (sort (lambda (a b) (string<? (symbol->string a) (symbol->string b))) (library-exports name)))

(test "a form makes a plugin, whose body runs when it is imported, on its own behalf"
  (value '(plugin counter
            (import (plugins-test))
            (define %n 0)
            (define step 1)
            (define (next!) (set! %n (+ %n step)) %n)
            (plugins-test:note! (current-owner))))
  (check-equal? '() (plugins-test:take-notes!))
  (value '(import (counter)))
  (check-equal? '((counter)) (plugins-test:take-notes!))
  (check-equal? '(counter:%scope counter:next! counter:step) (exports '(counter)))
  (check-equal? "step is a value, syntax or import of module (counter); evaluate its whole plugin form again to apply it"
    (plugins-test:raised-message (lambda () (eval-in-module '(define step 2) '(counter)))))
  (check-equal? '(1 2) (list (value '(counter:next!)) (value '(counter:next!)))))

(test "evaluated again, a plugin that has run runs again: every caller gets the new procedures, and a dropped one stays callable"
  (value '(plugin caller (import (counter)) (define (call) (list (counter:next!) counter:step))))
  (value '(import (caller)))
  (value '(plugin counter (define step 5) (define (next!) step) (define (fresh) 'fresh)))
  (check-equal? '(5 1) (value '(caller:call)))
  (check-equal? '(5 5 fresh) (value '(list (counter:next!) counter:step (counter:fresh))))
  (value '(plugin counter (define step 6) (define (next!) step)))
  (check-equal? '(6 fresh) (value '(list (counter:next!) (counter:fresh))))
  (check-equal? '(counter:%scope counter:next! counter:step) (exports '(counter))))

(test "a mistake in a plugin that runs is placed, and leaves the plugin as it was"
  (check-equal? '("attempt to reference unbound identifier" (3 4))
    (raised "(define fine 1)\n(plugin counter\n  (nowhere)\n  (define (next!) 'broken))\n"))
  (value '(plugin other (import (counter)) (define (call) (counter:next!))))
  (check-equal? 6 (value '(begin (import (other)) (other:call)))))

(define (refused name) (format "a public name cannot be assigned; call it %~a, not" name))

(test "a public name the plugin assigns is refused where it is assigned, in a form and in a file, and a plugin that runs stays"
  (check-equal? (list (refused 'count) '(3 24))
    (raised "(plugin tally\n  (define count 0)\n  (define (bump) (set! count (+ count 1)) count))\n"))
  (value '(plugin tally (define count 0) (define (bump) 'before)))
  (value '(import (tally)))
  (check-equal? (list (refused 'count) '(3 24))
    (raised "(plugin tally\n  (define count 0)\n  (define (bump) (set! count (+ count 1)) count))\n"))
  (check-equal? '(before 0) (value '(list (tally:bump) tally:count)))
  (check-equal? (list (refused 'count) '(4 22))
    (file-raises 'assigns "#!kernel\n(plugin assigns)\n(define count 0)\n(define (bump) (set! count (+ count 1)) count)\n")))

(test "a mistake leaves the plugin that runs, whatever its form is evaluated through and whatever Chez finds it by"
  (value '(define-syntax tally-again (syntax-rules () [(_ name form ...) (plugin name form ...)])))
  (for-each
    (lambda (forms)
      (for-each
        (lambda (form)
          (check (string? (plugins-test:raised-message (lambda () (value form)))))
          (check-equal? '(before 0) (value '(list (tally:bump) tally:count))))
        `((plugin tally ,@forms) (begin (plugin tally ,@forms)) (eval '(plugin tally ,@forms)) (tally-again tally ,@forms))))
    '(((define count 0) (define (bump) (set! count 1)))
      ((define-syntax inc! (syntax-rules () [(_ v) (set! v (+ v 1))])) (define count 0) (define (bump) (inc! count)))
      ((define-values (count other) (values 0 1)) (define (bump) (set! count 1)))))
  (value '(begin (plugin tally (define count 1) (define (bump) 'after))))
  (check-equal? '(after 1) (value '(list (tally:bump) tally:count))))

(test "a local variable of a public name's spelling is assigned as any other"
  (value '(plugin local (define count 1) (define (up count) (set! count (+ count 1)) count) (define (get) count)))
  (check-equal? '(6 1 1) (value '(begin (import (local)) (list (local:up 5) (local:get) local:count)))))

(test "a plugin whose body raised says how to mend it, and runs once its form is mended"
  (value '(plugin halfway (define (f) 1) (car '())))
  (check-equal? "() is not a pair" (plugins-test:raised-message (lambda () (value '(import (halfway))))))
  (value '(plugin on-halfway (import (halfway)) (define (g) (halfway:f))))
  (check-equal? "module (halfway) failed to load; fix it, then evaluate its whole plugin form again"
    (plugins-test:raised-message (lambda () (value '(import (on-halfway))))))
  (value '(plugin halfway (define (f) 2) (define v 2)))
  (check-equal? '(2 2) (value '(begin (import (halfway)) (list (halfway:f) halfway:v)))))

(test "when a body raises as it runs again, code can still name the procedures, and a value says what to do"
  (check-equal? "() is not a pair" (plugins-test:raised-message (lambda () (value '(plugin halfway (define (f) 3) (define v 3) (car '()))))))
  (check-equal? 3 (value '(halfway:f)))
  (check-equal? "the plugin (halfway) failed as it ran again; mend its form and evaluate it, to use"
    (plugins-test:raised-message (lambda () (value 'halfway:v))))
  (value '(plugin halfway (define (f) 4) (define v 4)))
  (check-equal? '(4 4) (value '(list (halfway:f) halfway:v))))

(test "use-plugin and an import in a file's plugin take a plugin a form made"
  (value '(use-plugin counter (config (define used (counter:next!)))))
  (check-equal? 6 (value 'used))
  (plugins-test:write-lib-module! '(file-user) '((import (counter)) (define (call) (counter:next!))))
  (check-equal? 6 (value '(begin (import (file-user)) (file-user:call)))))

(define far '((define (who) 'file)))
(plugins-test:write-lib-module! '(far) far)
(define far-file (plugins-test:home-path ".config" "example" "lib" "far.sls"))

(test "a form that takes a plugin file's name, or a library's, is refused, whatever it is evaluated through"
  (define (refused? form) (guard (c [(syntax-violation? c) (eq? 'plugin (condition-who c))]) (value form) #f))
  (define (all-refused?)
    (for-all refused?
      '((plugin far (define (who) 'form))
        (begin (plugin far (define (who) 'form)))
        (eval '(plugin far (define (who) 'form)))
        (make-far))))
  (check-equal? (list (format "the name is taken by ~a" far-file) '(1 1)) (raised "(plugin far (define (who) 'form))\n"))
  (value '(define-syntax make-far (syntax-rules () [(_) (plugin far (define (who) 'form))])))
  (check (all-refused?))
  (check-equal? 'file (value '(begin (import (far)) (far:who))))
  (check (all-refused?))
  (check-equal? 'file (value '(far:who)))
  (check (refused? '(plugin example (define (x) 1))))
  (check (refused? '(plugin chezscheme (define (x) 1))))
  (check (refused? '(plugin plugins (define (x) 1)))))

(test "a plugin a macro makes has the names the macro writes, and those it is given"
  (value '(define-syntax make (syntax-rules () [(_ name given) (plugin name (define (own) 'own) (define (given) (list 'given (own))))])))
  (value '(make made hello))
  (check-equal? '(made:%scope made:hello made:own) (exports '(made)))
  (check-equal? '(hello own) (value '(begin (import (made)) (made:hello))))
  (value '(define-syntax make-fixed (syntax-rules () [(_) (plugin fixed (define (f) 1))])))
  (check-equal? "a macro wrote this plugin's name itself, so nothing can import it; let the macro take the name"
    (plugins-test:raised-message (lambda () (value '(make-fixed)))))
  (value '(plugin fixed (define (f) 1)))
  (check-equal? 1 (value '(begin (import (fixed)) (fixed:f)))))

(test "a form's plugin is compiled as a file's is, whatever the settings, and where they cannot be put right it is refused"
  (dynamic-wind
    (lambda () (optimize-level 3))
    (lambda ()
      (value '(plugin careful (define (f s) (vector-ref s 1))))
      (check-raises assertion-violation? (value '(begin (import (careful)) (careful:f "abcdefgh"))))
      (check-equal? '("optimize-level is set, and a plugin compiled so could corrupt memory or not be stopped" (1 8))
        (raised "(begin (plugin careless (define (f s) (vector-ref s 1))))\n")))
    (lambda () (optimize-level 2))))

(define heading-message
  "expected (plugin name form ...), or (plugin name) as the first form of a file that is a plugin")

(define misplaced "a plugin is made at the top level, or by its file's first form, not here")

(test "a plugin form inside another form is refused where it stands"
  (check-equal? '("invalid context for library form" (2 11)) (raised "(let ()\n  (plugin inner (define x 1))\n  1)\n"))
  (check-equal? (list misplaced '(2 4)) (raised "(plugin outer\n  (plugin inner (define x 1)))\n"))
  (check-equal? (list heading-message '(1 1)) (raised "(plugin (define x 1))\n")))

(test "a whole text that starts with (plugin name) is that plugin; anywhere else the heading is refused"
  (run-text "#!kernel\n(plugin whole)\n(define (f) 'whole)\n(define (g) (list (f)))\n" "whole.ss")
  (check-equal? '(whole) (value '(begin (import (whole)) (whole:g))))
  (check-equal? (list heading-message '(2 1)) (raised "(define x 1)\n(plugin late)\n(define y 1)\n"))
  (check-equal? (list misplaced '(3 2)) (raised "#!kernel\n(plugin early)\n(plugin late)\n"))
  (check-equal? '("invalid syntax" (4 3)) (raised "#!kernel\n(plugin wrong)\n(define (f)\n  (if))\n")))

(test "a plugin's file starts with its own name's heading"
  (check-equal? '("a file imported as (misnamed) starts with (plugin misnamed), not" (2 9)) (file-raises 'misnamed "#!kernel\n(plugin other)\n(define (f) 1)\n"))
  (check-equal? '("a file imported as (headless) starts with (plugin headless), not" (2 1))
    (file-raises 'headless "#!kernel\n(define (f) 1)\n"))
  (check-equal? '("a file imported as (wrapped) starts with (plugin wrapped), not" (2 1))
    (file-raises 'wrapped "#!kernel\n(plugin wrapped\n  (define (f) 1))\n"))
  (check-equal? '("a file imported as (nameless) starts with (plugin nameless), not" (2 1)) (file-raises 'nameless "#!kernel\n(plugin)\n(define (f) 1)\n"))
  (check-equal? '("a file imported as (unnamed) starts with (plugin unnamed), not" (2 1)) (file-raises 'unnamed "#!kernel\n(plugin (define (f) 1))\n"))
  (check-equal? (format "~a: a file imported as (empty) starts with (plugin empty), not ()" (plugins-test:home-path ".config" "example" "lib" "empty.sls"))
    (begin
      (file-raises 'empty "#!kernel\n")
      (guard (c [(condition? c) (reported-text c)]) (value '(import (empty)))))))

(test "load reads a script with a language line or without, a form at a time, and a use-plugin line in it means what it does in the configuration"
  (let ([path (plugins-test:home-path "script.ss")])
    (define (load-text text) (plugins-test:write-file! path text) (value `(load ,path)))
    (for-each
      (lambda (line name)
        (load-text (format "~a(plugin ~a)\n(define (who) '~a)\n" line name name))
        (check-equal? name (value `(begin (import (,name)) (,(string->symbol (format "~a:who" name)))))))
      '("#!kernel\n" "" ";; no language line\n") '(lined unlined commented))
    (load-text "#!kernel\n(define loaded (counter:next!))\n(define after (list loaded))\n")
    (check-equal? '(6) (value 'after))
    (for-each
      (lambda (line)
        (check-equal? 1
          (length (test-runner:reports-during
                    (lambda ()
                      (load-text (string-append line "(use-plugin counter (config (define configured (counter:next!)) (car '())))\n(define loaded 'after-it)\n"))))))
        (check-equal? '(6 after-it) (value '(list configured loaded)))
        (value '(define configured #f)))
      '("#!kernel\n" ""))))

(test "the configuration has use-plugin with no import, loses only the forms that fail, and is no plugin"
  (plugins-test:write-file! (plugins-test:configuration-path)
    (string-append "#!kernel\n(plugin settings)\n(plugin tools (import (plugins-test)) (define (note x) (plugins-test:note! x)))\n"
      "(use-plugin tools (config (tools:note 1) (car '()) (tools:note 2)))\n(define x)\n"))
  (check-equal? '(2 4) (map plugins-test:reported-line (test-runner:reports-during plugins:load-configuration!)))
  (check-equal? '(1 2) (plugins-test:take-notes!)))
