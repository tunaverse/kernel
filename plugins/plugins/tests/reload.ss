(import (tuna) (test) (test-runner) (plugins) (plugins-test))

(define (lib-file name) (plugins-test:home-path ".config" "tuna" "lib" name))

(define (reloaded) (call-with-values plugins:reload! list))

(define loads '())

(define (note-load load instance) (set! loads (cons (owner-name instance) loads)) (load instance))

(define (loads-during thunk)
  (set! loads '())
  (advice-add! module-loaded note-load)
  (let ([result (thunk)])
    (advice-remove! module-loaded note-load)
    (list result (reverse loads))))

(define (write-counter! step)
  (plugins-test:write-file! (lib-file "counter.sls")
    (format "~s\n" `(library (counter) (export bump!) (import (chezscheme))
                      (define n 0)
                      (define (bump!) (set! n (+ n ,step)) n)))))

(plugins-test:write-lib-module! '(greet) '((define (text) "Hello")))
(plugins-test:write-lib-module! '(greeter) '((import (greet)) (define (text) (greet:text))))
(write-counter! 1)
(plugins-test:write-lib-module! '(counting) '((import (counter)) (define (count!) (bump!))))
(plugins-test:write-lib-module! '(low) '((define (x) 'one)))
(plugins-test:write-lib-module! '(high) '((import (low)) (define (x) (low:x))))

(define configuration
  '((import (tuna) (plugins-test) (greeter) (counting))
    (plugins-test:note! 'read)))

(plugins-test:load-configuration! configuration)
(load-module! '(high))
(plugins-test:take-notes!)

(test "with nothing changed on disk, reload! reloads nothing and does not read the configuration again"
  (check-equal? '((() #f ()) ()) (loads-during reloaded))
  (check-equal? '() (plugins-test:take-notes!)))

(test "a module whose file changed reloads with its loaded importers, in one reload, and the rest stay"
  (plugins-test:write-lib-module! '(greet) '((define (text) "Howdy")))
  (check-equal? '((((greet)) #f ()) ((greet) (greeter))) (loads-during reloaded))
  (check-equal? "Howdy" (greeter:text))
  (check-equal? '(read) (plugins-test:take-notes!))
  (check-equal? '(() #f ()) (reloaded)))

(test "a configuration that changed is read again, once, and only while it differs from what was read"
  (plugins-test:write-configuration! (append configuration '((define edited 'yes))))
  (check-equal? '(() #t ()) (reloaded))
  (check-equal? '(read) (plugins-test:take-notes!))
  (check-equal? 'yes (plugins-test:at-repl 'edited))
  (check-equal? '(() #f ()) (reloaded))
  (check-equal? '() (plugins-test:take-notes!)))

(test "a reload that reads the configuration again, since the configuration imports a module it unloads, is the only read"
  (plugins-test:write-configuration! (append configuration '((define edited 'again))))
  (plugins-test:write-lib-module! '(greet) '((define (text) "Hi")))
  (check-equal? '(((greet)) #t ()) (reloaded))
  (check-equal? '(read) (plugins-test:take-notes!))
  (check-equal? (list "Hi" 'again) (list (greeter:text) (plugins-test:at-repl 'edited))))

(test "a reload that fails leaves no object for a module it recompiled, so the next reload! takes that module again"
  (plugins-test:write-lib-module! '(low) '((define (x) 'two)))
  (plugins-test:write-lib-module! '(high) '((import (low)) (define)))
  (check (guard (c [(syntax-violation? c) #t]) (plugins:reload!) #f))
  (check-equal? 'one (high:x))
  (plugins-test:write-lib-module! '(high) '((import (low)) (define (x) (list (low:x)))))
  (check-equal? '(((low) (high)) #f ()) (reloaded))
  (check-equal? '(two) (high:x)))

(test "a plain library whose file changed is named for a restart and not reloaded: Chez keeps the instance it loaded"
  (check-equal? 1 (counting:count!))
  (write-counter! 10)
  (check-equal? '(() #f ((counter))) (reloaded))
  (check-equal? 2 (counting:count!))
  (plugins-test:write-lib-module! '(counting) '((import (counter)) (define (count!) (* 100 (bump!)))))
  (check-equal? '(((counting)) #f ((counter))) (reloaded))
  (check-equal? 300 (counting:count!))
  (plugins-test:take-notes!))
