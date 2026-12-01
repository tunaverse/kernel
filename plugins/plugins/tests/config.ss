(import (tuna) (test) (test-runner) (plugins) (options) (plugins-test))

(define spell-root (plugins-test:home-path "src" "spell" "src"))

(plugins-test:write-module! spell-root '(spell)
  '((import (spell words) (hooks) (options) (plugins-test))
    (options:define-option language "en" string? "The dictionary's language.")
    (hooks:define-hook after-check)
    (define (check w) (after-check w) (string-append (spell/words:lookup w) " in " (language)))
    (define-syntax with-word (syntax-rules () [(_ w e) (let ([w "word"]) e)]))
    (plugins-test:note! 'spell-body)))
(plugins-test:write-module! spell-root '(spell words) '((define (lookup w) (string-append "found " w))))

(define config-notes '(spell-config (internal "found a" macro "word") (hook "B") (after "found b in en-GB" "X")))

(plugins-test:load-configuration!
  '((import (tuna) (hooks) (options) (plugins-test))
    (use-plugin spell (local "~/src/spell")
      (config
        (plugins-test:note! 'spell-config)
        (options:set! spell:language "en-GB")
        (define (shout w) (string-upcase w))
        (hooks:add! spell:after-check (lambda (w) (plugins-test:note! (list 'hook (shout w)))))
        (plugins-test:note! (list 'internal (spell/words:lookup "a") 'macro (spell:with-word w w)))))
    (plugins-test:note! (list 'after (spell:check "b") (shout "x")))))

(define first-notes (plugins-test:take-notes!))

(define (settings) (options:settings spell:language))

(test "a line's config forms run once the line has loaded the plugin, as top-level forms of the configuration that see every loaded module's names"
  (check-equal? (cons 'spell-body config-notes) first-notes)
  (check-equal? '(((init) "en-GB")) (settings)))

(test "reading the configuration again runs the config forms again, and the plugin keeps running"
  (let ([spell (module-owner '(spell))])
    (plugins:load-configuration!)
    (check-equal? config-notes (plugins-test:take-notes!))
    (check-equal? spell (module-owner '(spell)))
    (check-equal? '(((init) "en-GB")) (settings))))

(test "a line evaluated alone as the configuration's runs its config forms as the configuration's"
  (plugins-test:as-configuration '(use-plugin spell (local "~/src/spell") (config (options:set! spell:language "de"))))
  (check-equal? '(((init) "de")) (settings)))

(test "a reload of the plugin reads the configuration again, so only the file's config forms hold"
  (reload-modules! '((spell)))
  (check-equal? (cons 'spell-body config-notes) (plugins-test:take-notes!))
  (check-equal? '(((init) "en-GB")) (settings)))

(test "an unload of the plugin reads the configuration again, which loads a new instance"
  (let ([old (module-owner '(spell))])
    (unload-owner! old)
    (check-equal? (cons 'spell-body config-notes) (plugins-test:take-notes!))
    (check (not (owner-live? old)))
    (check (not (eq? old (module-owner '(spell)))))
    (check-equal? '(((init) "en-GB")) (settings))))

(test "a line evaluated at the REPL runs its config forms as the REPL's"
  (plugins-test:at-repl '(use-plugin spell (local "~/src/spell") (config (options:set! spell:language "fr") (plugins-test:note! 'typed))))
  (check-equal? '(typed) (plugins-test:take-notes!))
  (check-equal? '(((repl) "fr") ((init) "en-GB")) (settings)))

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
    '((import (options)) (options:define-option level 1 fixnum? "A level.") (car '())))
  (plugins-test:write-file! (plugins-test:home-path "src" "nothere" "src" "other.sls") "#!tuna\n(define (x) 1)\n")
  (plugins-test:at-repl '(options:unset! spell:language))
  (plugins-test:commit! "dict" '(("src/dict.sls" . "#!tuna\n(define (words) '(\"a\" \"b\"))\n")))
  (plugins-test:write-file! (plugins-test:configuration-path)
    (string-append
      "(import (tuna) (options) (plugins-test))\n"
      "(use-plugin nothere (local \"~/src/nothere\") (config (plugins-test:note! 'nothere)))\n"
      "(use-plugin dict (git \"" (plugins-test:remote-url "dict") "\") (commit \"0000000\") (config (plugins-test:note! 'dict)))\n"
      "(use-plugin broken (local \"~/src/broken\") (config (options:set! broken:level 3) (plugins-test:note! 'broken)))\n"
      "(use-plugin spell (local \"~/src/spell\")\n"
      "  (config\n"
      "    (options:set! spell:language 42)\n"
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
    (check-equal? '(second last (after "en")) (plugins-test:take-notes!))
    (check-equal? '() (owner-changes (plugins:configuration-owner)))))
