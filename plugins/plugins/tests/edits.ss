(import (tuna) (test) (plugins) (plugins-test) (plugins-test remotes))

(define spell-commits (plugins-test/remotes:commits "spell"))
(define dict-commit (plugins-test:commit! "dict" '(("src/dict.sls" . "#!tuna\n(define (words) '(\"a\" \"b\"))\n"))))

(define (configuration spell-commit spell-line-start dict-commit-clause)
  (string-append
    "(import (options) (plugins))\n"
    "(import (tuna) (plugins-test)) ; spelling below\n"
    spell-line-start "(use-plugin spell (git \"" (plugins-test/remotes:url "spell") "\") ; bob's fork\n"
    "  (commit \"" spell-commit "\")   ; pinned\n"
    "  (config\n"
    "    ;; British\n"
    "    (options:set! spell:language \"en-GB\")\n"
    "    (plugins-test:note! (list 'config (spell:dictionary-path)))))\n"
    "(use-plugin dict (git \"" (plugins-test:remote-url "dict") "\")" dict-commit-clause " ; newest\n"
    "  (config (plugins-test:note! 'dict-config)))\n"))

(plugins-test:write-file! (plugins-test:configuration-path) (configuration (plugins-test:short (car spell-commits)) "" ""))
(plugins:load-configuration!)
(plugins-test:take-notes!)

(test "update! writes only the commit into the line, replacing its commit or adding one after its source, and the configuration read again runs the config forms"
  (plugins:update! 'spell)
  (check-equal? '((config "/usr/share/hunspell/en-GB") dict-config) (plugins-test:take-notes!))
  (plugins:update! 'dict)
  (check-equal? '((config "/usr/share/hunspell/en-GB") dict-config) (plugins-test:take-notes!))
  (check-equal? (configuration (cadr spell-commits) "" (format " (commit ~s)" dict-commit))
    (plugins-test:read-file (plugins-test:configuration-path))))

(test "remove! comments out the line, its config forms with it"
  (plugins:remove! 'spell)
  (check-equal? '(dict-config) (plugins-test:take-notes!))
  (check-equal? (configuration (cadr spell-commits) "#;" (format " (commit ~s)" dict-commit))
    (plugins-test:read-file (plugins-test:configuration-path)))
  (check-equal? '(dict) (plugins:installed)))

(test "the configuration read again runs neither a removed line nor its forms, and the plugin stays unloaded"
  (plugins:load-configuration!)
  (check-equal? '(dict-config) (plugins-test:take-notes!))
  (check-equal? "module (spell) is unloaded" (plugins-test:raised-message (lambda () (plugins-test:at-repl '(spell:dictionary-path))))))
