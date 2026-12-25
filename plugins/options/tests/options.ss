#!kernel
(import (kernel) (kernel program) (test) (test-runner) (options) (hooks) (scopes) (plugins) (rename (only (chezscheme) sleep) (sleep chez:sleep)))

(define (sleep-ms ms)
  (chez:sleep (make-time 'time-duration (* (mod ms 1000) 1000000) (quotient ms 1000))))

(define (raised-message thunk)
  (guard (c [#t (if (message-condition? c) (condition-message c) c)]) (thunk) #f))

(define (in-thread thunk)
  (let ([result #f])
    (join-task (fork-task (lambda (restore) (set! result (thunk)))))
    result))

(define (as-test-owner thunk) (call-as-owner '(test) thunk))

(define changes '())

(options:define-option level 0 fixnum?)
(options:define-option width 70 fixnum? "Width of filled lines."
  (lambda (v) (set! changes (cons (list v (scopes:current) (current-owner)) changes))))
(options:define-option name "x" string?)
(options:define-option level-1 0 fixnum?)
(options:define-option level-2 0 fixnum?)
(options:define-option level-3 0 fixnum?)
(options:define-option name-3 "x" string?)
(options:define-option width-4 70 fixnum? "Width of filled lines."
  (lambda (v) (set! changes (cons (list v (scopes:current) (current-owner)) changes))))
(options:define-option level-5 0 fixnum?)
(options:define-option level-6 0 fixnum?)
(options:define-option level-7 0 fixnum?)
(options:define-option level-8 0 fixnum?)
(options:define-option level-9 0 fixnum?)
(options:define-option level-10 0 fixnum?)
(options:define-option level-11 0 fixnum?)
(options:define-option level-12 0 fixnum?)
(options:define-option level-13 0 fixnum?)
(options:define-option level-14 0 fixnum?)
(options:define-option level-15 0 fixnum?)
(options:define-option name-15 "x" string?)
(options:define-option width-16 70 fixnum? "Width of filled lines."
  (lambda (v) (set! changes (cons (list v (scopes:current) (current-owner)) changes))))

;; Chez finds a module stale when its source is newer than its object, and
;; file times step with the kernel's clock tick, 1 to 10 ms, so a rewrite
;; in the tick of the last compile would look unchanged.
(define (write-module! name text)
  (suspend (lambda (resume) (fork-task (lambda (restore) (sleep-ms 10) (resume void)))))
  (call-with-output-file (string-append (getenv "HOME") "/.config/" program-name "/lib/" name ".sls")
    (lambda (p) (put-string p text))
    'replace))

(test "a read gives the innermost binding, else the local value, else the setting, else the default"
  (let ([o '(read order)] [s (scopes:make)])
    (check-equal? 0 (level-1))
    (call-as-owner o (lambda () (options:set! level-1 1)))
    (check-equal? 1 (level-1))
    (parameterize ([scopes:current s])
      (call-as-owner o (lambda () (options:set-local! level-1 2)))
      (check-equal? 2 (level-1))
      (options:with ([level-1 3])
        (check-equal? 3 (level-1))
        (check-equal? 1 (options:setting level-1))))
    (check-equal? 1 (level-1))
    (call-as-owner o (lambda () (options:unset! level-1)))
    (check-equal? 0 (level-1))
    (check-equal? 0 (options:default level-1))))

(test "the highest-ranked owner's setting is in effect, and settings lists each owner's, that one first"
  (let* ([low '(rank low)] [high '(rank high)])
    (call-as-owner low void)
    (call-as-owner high (lambda () (options:set! level-2 2)))
    (call-as-owner low (lambda () (options:set! level-2 1)))
    (check-equal? 2 (level-2))
    (check-equal? '(((rank high) 2) ((rank low) 1)) (options:settings level-2))
    (call-as-owner high (lambda () (options:unset! level-2)))
    (check-equal? 1 (level-2))))

(test "options:set! takes several options, and checks every value before setting any"
  (let ([o '(several)])
    (call-as-owner o (lambda () (options:set! level-3 5 name-3 "y")))
    (check-equal? '(5 "y") (list (level-3) (name-3)))
    (call-as-owner o (lambda () (check-raises assertion-violation? (options:set! level-3 6 name-3 'not-a-string))))
    (check-equal? '(5 "y") (list (level-3) (name-3)))
    (call-as-owner o (lambda () (options:unset! level-3 name-3)))
    (check-equal? '(0 "x") (list (level-3) (name-3)))))

(test "a change of value calls on-change as the defining module, with the scope bound, then options:changed"
  (let ([o '(changing)] [s (scopes:make)] [told '()])
    (define (note option v) (set! told (cons (list option v) told)))
    (as-test-owner (lambda () (hooks:add! options:changed note)))
    (set! changes '())
    (call-as-owner o (lambda () (options:set! width-4 80)))
    (call-as-owner o (lambda () (options:set! width-4 80)))
    (call-as-owner o (lambda () (parameterize ([scopes:current s]) (options:set-local! width-4 90))))
    (check-equal? (list (list 80 #f (current-owner)) (list 90 s (current-owner))) (reverse changes))
    (check-equal? (list (list width-4 80) (list width-4 90)) (reverse told))))

(test "a default that fails the check is refused"
  (write-module! "odd-default" "#!kernel\n(plugin odd-default)\n(import (options))\n(options:define-option odd-default 'x fixnum?)\n")
  (check-raises assertion-violation? (load-module! '(odd-default))))

(test "options:with checks its values, survives a pause, and parameterize refuses an option"
  (check-raises assertion-violation? (options:with ([level 'x]) (level)))
  (options:with ([level 7])
    (suspend (lambda (resume) (fork-task (lambda (restore) (sleep-ms 1) (resume void)))))
    (check-equal? 7 (level)))
  (check-raises assertion-violation? (parameterize ([level 3]) (level))))

(test "options:set-local! needs a current scope, and local? says whether the scope holds a value of its own"
  (let ([s (scopes:make)])
    (check-raises assertion-violation? (as-test-owner (lambda () (options:set-local! level 4))))
    (check (not (options:local? level)))
    (parameterize ([scopes:current s])
      (check (not (options:local? level)))
      (options:with ([level 5]) (check (not (options:local? level))))
      (as-test-owner (lambda () (options:set-local! level 4)))
      (check (options:local? level))
      (as-test-owner (lambda () (options:unset-local! level)))
      (check (not (options:local? level))))))

(test "an option is an option, with its documentation"
  (check (options:option? level))
  (check (not (options:option? car)))
  (check-equal? "Width of filled lines." (options:documentation width))
  (check-equal? #f (options:documentation level)))

(test "other threads read whole values while the main thread changes them"
  (let ([s (scopes:make)] [stop? #f] [mutex (make-mutex)] [seen '()] [init '(options init)] [local-seen? #f])
    (define (reader scope)
      (fork-task
        (lambda (restore)
          (parameterize ([scopes:current scope])
            (let loop ([values '()])
              (if stop?
                  (with-mutex mutex (set! seen (append values seen)))
                  (loop (let ([v (level-5)])
                          (when (<= 100 v 109) (set! local-seen? #t))
                          (if (memv v values) values (cons v values))))))))))
    (let ([readers (list (reader #f) (reader #f) (reader s) (reader s))])
      (as-test-owner
        (lambda ()
          ;; A busy machine may not run a reader in a scope while the first
          ;; changes are made, so changes go on until one has read a local
          ;; value.
          (do ([i 0 (+ i 1)]) ((and (>= i 5000) (or local-seen? (>= i 1000000))))
            (options:set! level-5 (fxmod i 10))
            (parameterize ([scopes:current s])
              (options:set-local! level-5 (fx+ 100 (fxmod i 10)))
              (when (fxeven? i) (options:unset-local! level-5)))
            (call-as-owner init (lambda () (options:set! level-5 (fx+ 200 (fxmod i 10)))))
            (when (fxeven? i) (call-as-owner init (lambda () (options:unset! level-5)))))))
      (set! stop? #t)
      (for-each join-task readers))
    (check (for-all (lambda (v) (and (fixnum? v) (or (< v 10) (<= 100 v 109) (<= 200 v 209)))) seen))
    (check (exists (lambda (v) (<= 100 v 109)) seen))))

(test "a binding holds only on its own thread; a thread forked in it starts with none"
  (as-test-owner (lambda () (options:set! level-6 3)))
  (options:with ([level-6 7])
    (check-equal? 7 (level-6))
    (check-equal? 3 (in-thread level-6))
    (check-equal? '(4 3) (in-thread (lambda () (list (options:with ([level-6 4]) (level-6)) (level-6)))))
    (check-equal? 3 (in-thread (lambda () (in-thread level-6))))
    (check-equal? 7 (level-6))
    (options:with ([level-6 8]) (check-equal? 8 (level-6)))
    (check-equal? 7 (level-6)))
  (check-equal? 3 (in-thread level-6)))

(test "only the main thread changes options"
  (let ([s (scopes:make)] [o '(threaded)])
    (for-each
      (lambda (thunk)
        (check-equal? "only the main thread makes changes"
          (in-thread (lambda () (raised-message (lambda () (call-as-owner o thunk)))))))
      (list (lambda () (options:set! level-7 5))
            (lambda () (options:unset! level-7))
            (lambda () (parameterize ([scopes:current s]) (options:set-local! level-7 5)))))
    (check-equal? '() (options:settings level-7))))

(test "a scope's local values go with the scope"
  (let ([kept (list (scopes:make) (scopes:make))])
    (as-test-owner
      (lambda ()
        (let ([dropped (map (lambda (i) (scopes:make)) (iota 200))])
          (for-each (lambda (s i) (parameterize ([scopes:current s]) (options:set-local! level i))) dropped (iota 200))
          (for-each (lambda (s) (parameterize ([scopes:current s]) (options:set-local! level 1))) kept)
          (keep-live dropped))
        (do ([i 0 (+ i 1)]) ((= i 3)) (test-runner:collect-garbage))
        (parameterize ([scopes:current (car kept)]) (options:set-local! level 2))
        (check-equal? '(2 1) (map (lambda (s) (parameterize ([scopes:current s]) (level))) kept))
        (for-each (lambda (s) (parameterize ([scopes:current s]) (options:unset-local! level))) kept)
        (check-equal? '(0 0) (map (lambda (s) (parameterize ([scopes:current s]) (level))) kept))))))

(test "a cancel never leaves a setting half made"
  (let ([s (scopes:make)] [owner '(options stress)] [cancelled 0])
    (do ([i 0 (+ i 1)]) ((= i 300))
      (let ([t (spawn-task
                 (lambda (restore)
                   (call-as-owner owner
                     (lambda ()
                       (let loop ()
                         (options:set! level-8 5)
                         (options:unset! level-8)
                         (parameterize ([scopes:current s])
                           (options:set-local! level-8 6)
                           (options:unset-local! level-8))
                         (loop))))))])
        (fork-task (lambda (restore) (sleep-ms (random 3)) (cancel-task t)))
        (let-values ([(how detail) (join-task t)])
          (when (eq? how 'cancelled) (set! cancelled (+ cancelled 1))))))
    (check (> cancelled 250))
    (check (memv (level-8) '(0 5)))
    (check (memv (parameterize ([scopes:current s]) (level-8)) '(0 5 6)))
    (check (member (options:settings level-8) '(() (((options stress) 5)))))))

(test "local values in one scope are ranked as settings are: the highest-ranked owner's is in effect whatever order they were set in"
  (let* ([low '(local rank low)] [high '(local rank high)] [s (scopes:make)])
    (call-as-owner low void)
    (parameterize ([scopes:current s])
      (call-as-owner high (lambda () (options:set-local! level-9 2)))
      (call-as-owner low (lambda () (options:set-local! level-9 1)))
      (check-equal? 2 (level-9))
      (call-as-owner high (lambda () (options:unset-local! level-9)))
      (check-equal? 1 (level-9))
      (call-as-owner low (lambda () (options:unset-local! level-9)))
      (check-equal? 0 (level-9)))))

;; What the user does by a command, a key or M-: runs as (repl).
(define (as-user thunk) (call-as-owner (plugins:repl-owner) thunk))

(define (in s thunk) (parameterize ([scopes:current s]) (thunk)))

(test "in a scope, the user's own local value is in effect, then the file-local value, then any other local value, then the setting"
  (let ([plugin '(layers plugin)] [file '(layers file)] [s (scopes:make)])
    (in s
      (lambda ()
        (call-as-owner plugin (lambda () (options:set-local! level-10 1)))
        (call-as-owner file (lambda () (options:set-file-local! level-10 2)))
        (as-user (lambda () (options:set-local! level-10 3)))
        (check-equal? 3 (level-10))
        (as-user (lambda () (options:unset-local! level-10)))
        (check-equal? 2 (level-10))
        (call-as-owner file (lambda () (options:unset-file-local! level-10)))
        (check-equal? 1 (level-10))
        (call-as-owner plugin (lambda () (options:unset-local! level-10)))
        (check-equal? 0 (level-10))))))

(test "a file-local value beats the local value of a module that ranks above its owner and of an owner made after it"
  (write-module! "file-source" "#!kernel\n(plugin file-source)\n(import (options))\n(define %self (current-owner))\n(define (set-file! o v) (call-as-owner %self (lambda () (options:set-file-local! o v))))\n")
  (write-module! "above-file-source" "#!kernel\n(plugin above-file-source)\n(import (options) (file-source))\n(define %self (current-owner))\n(define (set-local! o v) (call-as-owner %self (lambda () (options:set-local! o v))))\n")
  (load-module! '(above-file-source))
  (check (owner<? '(file-source) '(above-file-source)))
  (let ([s (scopes:make)] [later '(made after the file)])
    (in s
      (lambda ()
        ((eval 'file-source:set-file! (environment '(file-source))) level-11 2)
        ((eval 'above-file-source:set-local! (environment '(above-file-source))) level-11 4)
        (call-as-owner later (lambda () (options:set-local! level-11 5)))
        (check-equal? 2 (level-11))))
    (check-equal? 2 (in s level-11))))

(test "the user's local value beats a file-local value whose owner was made after (repl)"
  (plugins:repl-owner)
  (let ([file '(file made late)] [s (scopes:make)])
    (check (owner<? (plugins:repl-owner) file))
    (in s
      (lambda ()
        (call-as-owner file (lambda () (options:set-file-local! level-12 2)))
        (check-equal? 2 (level-12))
        (as-user (lambda () (options:set-local! level-12 3)))
        (check-equal? 3 (level-12))
        (as-user (lambda () (options:unset-local! level-12)))))))

(test "among file-local values the highest-ranked owner's is in effect, whatever order they were set in"
  (let* ([low '(file rank low)] [high '(file rank high)] [s (scopes:make)])
    (call-as-owner low void)
    (in s
      (lambda ()
        (call-as-owner high (lambda () (options:set-file-local! level-13 2)))
        (call-as-owner low (lambda () (options:set-file-local! level-13 1)))
        (check-equal? 2 (level-13))
        (call-as-owner high (lambda () (options:unset-file-local! level-13)))
        (check-equal? 1 (level-13))
        (call-as-owner low (lambda () (options:unset-file-local! level-13)))
        (check-equal? 0 (level-13))))))

(test "an owner's local and file-local values of one option are independent"
  (let ([o '(both kinds)] [s (scopes:make)])
    (in s
      (lambda ()
        (call-as-owner o (lambda () (options:set-local! level-14 1) (options:set-file-local! level-14 2)))
        (check-equal? 2 (level-14))
        (call-as-owner o (lambda () (options:unset-local! level-14)))
        (check-equal? 2 (level-14))
        (call-as-owner o (lambda () (options:set-local! level-14 1) (options:unset-file-local! level-14)))
        (check-equal? 1 (level-14))
        (call-as-owner o (lambda () (options:unset-local! level-14)))))))

(test "options:set-file-local! needs a current scope and the main thread, and checks every value before setting any"
  (let ([o '(file checks)] [s (scopes:make)])
    (check-raises assertion-violation? (call-as-owner o (lambda () (options:set-file-local! level-15 4))))
    (check-equal? "only the main thread makes changes"
      (in-thread (lambda () (raised-message (lambda () (call-as-owner o (lambda () (in s (lambda () (options:set-file-local! level-15 4))))))))))
    (in s
      (lambda ()
        (call-as-owner o (lambda () (check-raises assertion-violation? (options:set-file-local! level-15 6 name-15 'not-a-string))))
        (check-equal? '(0 "x" #f #f) (list (level-15) (name-15) (options:local? level-15) (options:local? name-15)))
        (check-raises assertion-violation? (call-as-owner o (lambda () (options:set-file-local! level-15))))))))

(test "on-change and options:changed are told exactly when a file-local value changes the value in effect"
  (let ([file '(file told)] [s (scopes:make)] [told '()])
    (define (note option v) (when (eq? option width-16) (set! told (cons (list v (eq? (scopes:current) s)) told))))
    (as-test-owner (lambda () (hooks:add! options:changed note)))
    (set! changes '())
    (in s
      (lambda ()
        (as-user (lambda () (options:set-local! width-16 90)))
        (call-as-owner file (lambda () (options:set-file-local! width-16 80)))
        (as-user (lambda () (options:unset-local! width-16)))
        (call-as-owner file (lambda () (options:set-file-local! width-16 80)))
        (call-as-owner file (lambda () (options:unset-file-local! width-16)))))
    (check-equal? '((90 #t) (80 #t) (70 #t)) (reverse told))
    (check-equal? '(90 80 70) (map car (reverse changes)))))

