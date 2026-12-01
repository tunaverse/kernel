(import (tuna) (test) (plugins) (options) (hooks) (tables) (scopes) (plugins-test))

(define (at-repl form) (plugins-test:at-repl form))

(plugins-test:write-lib-module! '(saver)
  '((import (hooks) (options) (tables) (plugins-test))
    (hooks:define-hook after-save "Called with the path of each file saved.")
    (hooks:define-hook before-save)
    (options:define-option autosave-seconds 0 real?)
    (tables:define-table modes)
    (define (save! path) "Saves the file at a path." (before-save path) (after-save path) path)))
(plugins-test:write-lib-module! '(fill) '((import (options)) (options:define-option column 70 fixnum? "Width of filled lines.")))
(plugins-test:write-lib-module! '(prog)
  '((import (fill) (hooks) (options) (plugins-test))
    (hooks:define-hook mode-hook)
    (define (indent-buffer . arguments) (plugins-test:note! 'indent))
    (define (mode) (mode-hook))
    (options:set! fill:column 90)))
(plugins-test:write-lib-module! '(spell)
  '((import (saver) (hooks) (options) (plugins-test))
    (options:define-option language "en" string?)
    (define (dictionary-path) (string-append "/usr/share/dict/" (language)))
    (define (check path) (plugins-test:note! (list 'check path (dictionary-path))))
    (hooks:add! saver:after-save check)))

(plugins-test:load-configuration!
  '((import (tuna) (hooks) (options) (plugins-test))
    (import (spell) (saver) (fill) (prog))
    (options:set! spell:language "en-GB" fill:column 80 saver:autosave-seconds 30)
    (define spell:dictionary-path (lambda () "/home/groucho/words"))
    (define (announce save! path) (plugins-test:note! (list 'announce path)) (save! path))
    (advice-add! saver:save! announce)
    (hooks:remove! saver:after-save spell:check)
    (hooks:add! prog:mode-hook
      (lambda ()
        (options:set-local! fill:column 100)
        (hooks:add-local! saver:before-save prog:indent-buffer -10)))))

(test "the configuration's changes are its owner's, ranked above every module's, and a module's docstring is its definition's documentation"
  (check-equal? '(((init) override) ((spell) define)) (plugins-test:changes-of spell:dictionary-path))
  (check-equal? '(((init) "en-GB")) (options:settings spell:language))
  (check-equal? '(((init) 80) ((prog) 90)) (options:settings fill:column))
  (check-equal? "Saves the file at a path." (definition-documentation saver:save!)))

(test "the configuration's setting wins over a module's, and a module's is in effect where the configuration has none"
  (check-equal? '(80 "en-GB" 30) (list (fill:column) (spell:language) (saver:autosave-seconds)))
  (plugins-test:write-lib-module! '(corfu) '((import (options)) (options:define-option auto-delay 0.2 real?) (options:set! auto-delay 0.3)))
  (check-equal? 0.3 (at-repl '(begin (import (corfu)) (corfu:auto-delay)))))

(test "the configuration's removal of a module's hook entry holds, and its mode hook sets local values that options:with binds over"
  (saver:save! "x")
  (check-equal? '((announce "x")) (plugins-test:take-notes!))
  (let ([s (scopes:make)])
    (scopes:current s)
    (prog:mode)
    (check-equal? 100 (fill:column))
    (check-equal? 60 (options:with ([fill:column 60]) (fill:column)))
    (saver:save! "x")
    (check-equal? '((announce "x") indent) (plugins-test:take-notes!))
    (scopes:current #f)))

(test "the configuration's advice stays when its target is redefined in its module"
  (eval-in-module '(define (save! path) (plugins-test:note! 'saved) path) '(saver))
  (check-equal? "a" (saver:save! "a"))
  (check-equal? '((announce "a") saved) (plugins-test:take-notes!)))

(test "advice added twice by one owner is added once, the last added outermost"
  (at-repl '(define (exclaim save! path) (plugins-test:note! 'exclaim) (save! path)))
  (at-repl '(advice-add! saver:save! exclaim))
  (at-repl '(advice-add! saver:save! exclaim))
  (saver:save! "a")
  (check-equal? '(exclaim (announce "a") saved) (plugins-test:take-notes!)))

(test "the REPL removes the configuration's advice and its own alike"
  (at-repl '(advice-remove! saver:save! announce))
  (check-equal? '(((repl) advice) ((saver) define)) (plugins-test:changes-of saver:save!))
  (saver:save! "b")
  (check-equal? '(exclaim saved) (plugins-test:take-notes!))
  (at-repl '(advice-remove! saver:save! exclaim))
  (check-equal? '(((saver) define)) (plugins-test:changes-of saver:save!))
  (saver:save! "c")
  (check-equal? '(saved) (plugins-test:take-notes!)))

(test "only a changeable procedure takes advice, and advice is a procedure"
  (check-equal? "not a changeable procedure" (plugins-test:raised-message (lambda () (at-repl '(advice-add! car exclaim)))))
  (check-equal? "not a procedure" (plugins-test:raised-message (lambda () (at-repl '(advice-add! saver:save! 'exclaim))))))

(test "eval-in-module's definition assigns it for the module, so a procedure held earlier calls the new one, with no change and the configuration's override still in effect"
  (at-repl '(define held spell:check))
  (eval-in-module '(define (check path) (plugins-test:note! (list 'new-check path))) '(spell))
  (at-repl '(held "b.txt"))
  (check-equal? '((new-check "b.txt")) (plugins-test:take-notes!))
  (check-equal? '(((init) override) ((spell) define)) (plugins-test:changes-of spell:dictionary-path)))

(test "a new definition brings its own documentation"
  (eval-in-module '(define (save! path) "Saves quietly." path) '(saver))
  (check-equal? "Saves quietly." (definition-documentation saver:save!))
  (eval-in-module '(define (save! path) path) '(saver))
  (check-equal? #f (definition-documentation saver:save!)))

