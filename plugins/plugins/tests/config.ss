#!kernel
(import (kernel) (test) (test-runner) (plugins) (plugins-test))

(define spell-root (plugins-test:home-path "src" "spell" "src"))

(plugins-test:write-module! spell-root '(spell)
  '((import (spell words) (plugins-test))
    ;; Each owner's language, the newest first, so what each config form
    ;; sets shows whose it is.
    (define %languages '())
    (define (%others) (remp (lambda (setting) (equal? (car setting) (current-owner))) %languages))
    (define (set-language! language)
      (unless (string? language) (assertion-violation 'spell:set-language! "not a string" language))
      (set! %languages (cons (list (current-owner) language) (%others))))
    (define (unset-language!) (set! %languages (%others)))
    (define (settings) %languages)
    (define (language) (if (null? %languages) "en" (cadar %languages)))
    (define %after-check '())
    (define (add-after-check! f) (set! %after-check (append %after-check (list f))))
    (define (check w) (for-each (lambda (f) (f w)) %after-check) (string-append (spell/words:lookup w) " in " (language)))
    (define-syntax with-word (syntax-rules () [(_ w e) (let ([w "word"]) e)]))
    (plugins-test:note! 'spell-body)))
(plugins-test:write-module! spell-root '(spell words) '((define (lookup w) (string-append "found " w))))

(define config-notes '(spell-config (internal "found a" macro "word") (hook "B") (after "found b in en-GB" "X")))

(plugins-test:load-configuration!
  '((import (kernel) (plugins-test))
    (use-plugin spell (local "~/src/spell")
      (config
        (plugins-test:note! 'spell-config)
        (spell:set-language! "en-GB")
        (define (shout w) (string-upcase w))
        (spell:add-after-check! (lambda (w) (plugins-test:note! (list 'hook (shout w)))))
        (plugins-test:note! (list 'internal (spell/words:lookup "a") 'macro (spell:with-word w w)))))
    (plugins-test:note! (list 'after (spell:check "b") (shout "x")))))

(define first-notes (plugins-test:take-notes!))

(define (settings) (spell:settings))

(test "a line's config forms run once the line has loaded the plugin, as top-level forms of the configuration that see every loaded module's names"
  (check-equal? (cons 'spell-body config-notes) first-notes)
  (check-equal? '(((init) "en-GB")) (settings)))

(test "reading the configuration again runs the config forms again, adding to what they did, as Emacs's eval-buffer does, and the plugin keeps running"
  (plugins:load-configuration!)
  (check-equal? '(spell-config (internal "found a" macro "word") (hook "B") (hook "B") (after "found b in en-GB" "X"))
                (plugins-test:take-notes!))
  (check-equal? '(((init) "en-GB")) (settings)))

(test "a line has no value, whatever its last config form's is"
  (check-equal? (void) (plugins-test:at-repl '(use-plugin spell (config 5)))))

(test "a line evaluated alone as the configuration's runs its config forms as the configuration's"
  (plugins-test:as-configuration '(use-plugin spell (local "~/src/spell") (config (spell:set-language! "de"))))
  (check-equal? '(((init) "de")) (settings)))

(test "a line evaluated at the REPL runs its config forms as the REPL's"
  (plugins-test:at-repl '(use-plugin spell (local "~/src/spell") (config (spell:set-language! "fr") (plugins-test:note! 'typed))))
  (check-equal? '(typed) (plugins-test:take-notes!))
  (check-equal? '(((repl) "fr") ((init) "de")) (settings)))

(test "a config form that raises is reported, and the next one runs"
  (let ([reports (test-runner:reports-during
                   (lambda () (plugins-test:at-repl '(use-plugin spell (local "~/src/spell") (config (car '()) (plugins-test:note! 'next))))))])
    (check-equal? '(car) (map condition-who reports))
    (check-equal? '(next) (plugins-test:take-notes!))))

(test "config is a line's last clause, and only a top-level line has one"
  (for-each
    (lambda (form)
      (check-equal? 'use-plugin
        (guard (c [(syntax-violation? c) (condition-who c)]) (plugins-test:at-repl form))))
    '((begin (use-plugin spell (config (plugins-test:note! 'nested))))
      (use-plugin spell (config (plugins-test:note! 'first)) (local "~/src/spell"))))
  (check-equal? '() (plugins-test:take-notes!)))

(test "a line that raises is reported once with its line, its config forms do not run, and each failing config form of a line that loads is reported with its line"
  (plugins-test:write-module! (plugins-test:home-path "src" "broken" "src") '(broken)
    '((define (level) 1) (car '())))
  (plugins-test:write-file! (plugins-test:home-path "src" "nothere" "src" "other.sls") "#!kernel\n(plugin other)\n(define (x) 1)\n")
  (plugins-test:at-repl '(spell:unset-language!))
  (plugins-test:commit! "dict" '(("src/dict.sls" . "#!kernel\n(plugin dict)\n(define (words) '(\"a\" \"b\"))\n")))
  (plugins-test:write-file! (plugins-test:configuration-path)
    (string-append
      "(import (kernel) (plugins-test))\n"
      "(use-plugin nothere (local \"~/src/nothere\") (config (plugins-test:note! 'nothere)))\n"
      "(use-plugin dict (git \"" (plugins-test:remote-url "dict") "\") (commit \"0000000\") (config (plugins-test:note! 'dict)))\n"
      "(use-plugin broken (local \"~/src/broken\") (config (broken:level) (plugins-test:note! 'broken)))\n"
      "(use-plugin spell (local \"~/src/spell\")\n"
      "  (config\n"
      "    (spell:set-language! 42)\n"
      "    (plugins-test:note! 'second)\n"
      "    (let ((x)) x)\n"
      "    (spell:check)\n"
      "    (raise (make-error))\n"
      "    (plugins-test:note! 'last)))\n"
      "(plugins-test:note! (list 'after (spell:language)))\n"))
  (let ([reports (test-runner:reports-during plugins:load-configuration!)])
    (check-equal? '(2 3 4 7 9 10 11) (map plugins-test:reported-line reports))
    (check-equal? (list "plugin nothere holds no module (nothere)"
                        (string-append "commit 0000000 not found in " (plugins-test:remote-url "dict"))
                        "() is not a pair")
                  (map plugins-test:message (list-head reports 3)))
    (check-equal? '(second last (after "de")) (plugins-test:take-notes!))))
