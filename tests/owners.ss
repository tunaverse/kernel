#!kernel
(import (kernel) (test) (test-runner)
        (owners greet) (owners spell) (owners display) (owners theme)
        (rename (only (chezscheme) fork-thread) (fork-thread chez:fork-thread)))

(define (on-chez-thread thunk)
  (let ([result #f])
    (thread-join
      (chez:fork-thread
        (lambda ()
          (set! result (guard (c [(message-condition? c) (condition-message c)]) (thunk))))))
    result))

(define user '(owners user))

(test "current-owner names the module code runs for, and this-module the module the code is written in"
  (let ([spell '(owners spell)])
    (check-equal? '(owners greet) (call-as-owner spell owners/greet:module-name))
    (check-equal? spell (call-as-owner spell current-owner))
    (check-raises violation? (eval '(this-module) (interaction-environment)))))

(test "a changeable procedure is named by its exported name"
  (check-equal? "#<procedure owners/greet:text>" (format "~s" owners/greet:text)))

(test "override-set! replaces a definition's override, whoever set it, and override-remove! clears it"
  (check-equal? "-- themed --" (owners/display:mode-line))
  (check-equal? '(((owners theme) override) ((owners display) define))
                (map (lambda (c) (list (car c) (cadr c))) (definition-changes owners/display:mode-line)))
  (call-as-owner user (lambda () (override-set! owners/display:mode-line (lambda () "-- custom --"))))
  (check-equal? "-- custom --" (owners/display:mode-line))
  (check-equal? '(((owners user) override) ((owners display) define))
                (map (lambda (c) (list (car c) (cadr c))) (definition-changes owners/display:mode-line)))
  (call-as-owner user (lambda () (override-remove! owners/display:mode-line)))
  (check-equal? "-- plain --" (owners/display:mode-line))
  (check-equal? '(((owners display) define))
                (map (lambda (c) (list (car c) (cadr c))) (definition-changes owners/display:mode-line)))
  (check-raises assertion-violation? (call-as-owner user (lambda () (override-remove! car)))))

(test "advice-add! puts the newest advice outermost, and adding it again moves it there; advice-remove! removes it whoever added it"
  (let ([calls '()])
    (define (mark name) (lambda (next . arguments) (set! calls (cons name calls)) (apply next arguments)))
    (let ([a (mark 'a)] [b (mark 'b)])
      (call-as-owner user (lambda () (advice-add! owners/greet:text a)))
      (call-as-owner '(owners other) (lambda () (advice-add! owners/greet:text b)))
      (check-equal? "Hello, Harpo!" (owners/greet:text "Harpo"))
      (check-equal? '(b a) (reverse calls))
      (set! calls '())
      (call-as-owner user (lambda () (advice-add! owners/greet:text a)))
      (owners/greet:text "Harpo")
      (check-equal? '(a b) (reverse calls))
      (check-equal? '(((owners user) advice) ((owners other) advice) ((owners greet) define))
                    (map (lambda (c) (list (car c) (cadr c))) (definition-changes owners/greet:text)))
      (call-as-owner user (lambda () (advice-remove! owners/greet:text b) (advice-remove! owners/greet:text a)))
      (set! calls '())
      (owners/greet:text "Harpo")
      (check-equal? '() calls))))

(test "a thread Chez forked acts for no owner, so it neither changes nor spawns until it names one"
  (check-equal? "this code acts for no owner; name one with call-as-owner"
    (on-chez-thread (lambda () (advice-add! owners/display:mode-line (lambda (next) (next))))))
  (check-equal? #f (on-chez-thread current-owner))
  (check-equal? #f (call-as-owner '(owners greet) (lambda () (on-chez-thread current-owner))))
  (check-equal? "this thread acts for no owner; name one with call-as-owner"
    (on-chez-thread (lambda () (spawn-task (lambda (restore) (void))))))
  (let ([posted (on-chez-thread
                  (lambda ()
                    (call-as-owner '(owners greet)
                      (lambda () (spawn-task (lambda (restore) (current-owner)))))))])
    (check-equal? '(owners greet) (test-runner:join posted))))

(test "batch-ended's advice runs as the code that called batch-ended, and a raise in it is reported and the loop goes on"
  (let ([owners '()] [reported '()] [raised? #f])
    (define (note-owner ended) (set! owners (cons (current-owner) owners)) (ended))
    (define (boom ended) (unless raised? (set! raised? #t) (car '())) (ended))
    (define (keep next c) (set! reported (cons c reported)))
    (call-as-owner user (lambda () (advice-add! batch-ended note-owner) (advice-add! report keep)))
    (test-runner:wait-until (lambda () (pair? owners)))
    (check (for-all (lambda (o) (equal? o '(kernel))) owners))
    (call-as-owner user (lambda () (advice-add! batch-ended boom)))
    (test-runner:wait-until (lambda () (pair? reported)))
    (call-as-owner user (lambda () (advice-remove! batch-ended boom) (advice-remove! batch-ended note-owner) (advice-remove! report keep)))
    (check (assertion-violation? (car reported)))
    (let ([t (spawn-task (lambda (restore) 'goes-on))])
      (check-equal? 'goes-on (test-runner:join t)))))

(test "what batch-ended's advice spawns runs in the next batch"
  (let ([order '()] [once? #f])
    (define (post-once ended)
      (unless once?
        (set! once? #t)
        (set! order (cons 'batch-ended order))
        (call-as-owner user (lambda () (spawn-task (lambda (restore) (set! order (cons 'posted order)))))))
      (ended))
    (call-as-owner user (lambda () (advice-add! batch-ended post-once)))
    (set! order (cons 'form order))
    (test-runner:wait-until (lambda () (= 3 (length order))))
    (call-as-owner user (lambda () (advice-remove! batch-ended post-once)))
    (check-equal? '(form batch-ended posted) (reverse order))))

(test "a definition evaluated again in its module's file keeps the exported name"
  (eval-in-module '(define (mode-line) "-- again --") '(owners display))
  (call-as-owner user (lambda () (override-remove! owners/display:mode-line)))
  (check-equal? "-- again --" (owners/display:mode-line))
  (eval-in-module '(define mode-line (lambda () "-- once more --")) '(owners display))
  (check-equal? "-- once more --" (owners/display:mode-line)))

(test "owner<? ranks modules in the order they first loaded, a module above its imports, and other names above every module in the order first used"
  (check (owner<? '(owners display) '(owners theme)))
  (check (owner<? '(owners greet) '(owners spell)))
  (check (not (owner<? '(owners theme) '(owners display))))
  (call-as-owner '(owners first-name) void)
  (call-as-owner '(owners second-name) void)
  (check (owner<? '(owners theme) '(owners first-name)))
  (check (owner<? '(owners first-name) '(owners second-name)))
  (check-raises assertion-violation? (owner<? 'owners '(owners theme))))

(test "names are interned, so owners compare with eq?"
  (check (eq? (call-as-owner (list 'owners 'spell) current-owner) (call-as-owner (list 'owners 'spell) current-owner))))
