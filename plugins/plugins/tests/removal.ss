(import (tuna) (test) (test-runner) (plugins) (plugins-test) (plugins-test remotes))

(define plugins-folder (plugins-test:home-path ".local" "share" "tuna" "plugins"))

(define (write-mine! forms) (plugins-test:write-lib-module! '(mine) forms))

(plugins-test:write-file! (string-append plugins-folder "/kill-ring/src/kill-ring.sls")
  (plugins-test:module-text '((define (where) "a copy"))))
(plugins-test:write-file! (string-append plugins-folder "/kill-ring.installed") "((git \"https://example.org/kill-ring\"))\n")
(plugins-test:write-file! (plugins-test:home-path "src" "other" "src" "other.sls") (plugins-test:module-text '((define (name) "other"))))
(write-mine! '((define (text) "one")))

(define first-reports
  (test-runner:reports-during
    (lambda ()
      (plugins-test:load-configuration!
        `((import (tuna))
          (use-plugin other (local "~/src/other"))
          (use-plugin sources (git ,(plugins-test/remotes:url "sources")))
          (use-plugin compat)
          (use-plugin consult)
          (use-plugin kill-ring)
          (import (mine)))))))

(test "a copy of one of Tuna's own plugins goes, with a warning, when the line for it has no source and no index names it"
  (check-equal? (list (format "removed ~a/kill-ring: its line finds the plugin among Tuna's own plugins" plugins-folder))
    (map plugins-test:message first-reports))
  (check (warning? (car first-reports)))
  (check-equal? 'tuna (plugins:module-source '(kill-ring)))
  (check (not (file-exists? (string-append plugins-folder "/kill-ring"))))
  (check-equal? '(other sources compat consult) (plugins:installed)))

(test "a line typed at the REPL installs a removed plugin again"
  (plugins-test:at-repl '(use-plugin other (local "~/src/other")))
  (check-equal? "other" (plugins-test:at-repl '(other:name))))


(test "a line evaluated as the configuration's is a configuration line"
  (plugins-test:as-configuration `(use-plugin vertico (git ,(plugins-test/remotes:url "vertico"))))
  (check-equal? 10 (plugins-test:at-repl '(vertico:count)))
  (check-equal? '(other sources compat consult vertico) (plugins:installed)))

(test "an id names a folder, so a path is not an id"
  (for-each
    (lambda (thunk) (check-equal? "not a plugin id" (plugins-test:raised-message thunk)))
    (list (lambda () (plugins:remove! '|.|))
          (lambda () (plugins:remove! '..))
          (lambda () (plugins:update! '..))
          (lambda () (plugins:commit '|a/b|))))
  (check-equal? "not a use-plugin line" (plugins-test:raised-message (lambda () (plugins:install! '(use-plugin |.| (local "~/src/other")))))))

(test "a plugin installed from another source than its line's, such as a copy put in place by hand, is installed from the line with a warning"
  (let ([commits (plugins-test/remotes:commits "spell")] [spell-folder (string-append plugins-folder "/spell")])
    (plugins-test:write-file! (string-append spell-folder "/src/spell.sls") (plugins-test:module-text '((define (dictionary-path) "a copy"))))
    (let ([reports (test-runner:reports-during
                     (lambda ()
                       (plugins-test:load-configuration!
                         `((import (tuna) (options))
                           (use-plugin spell (git ,(plugins-test/remotes:url "spell")) (commit ,(plugins-test:short (car commits))))
                           (options:set! spell:language "en-GB")
                           (define spell:dictionary-path (lambda () "/home/groucho/words"))))))])
      (check-equal? (list (format "replaced ~a, installed from another source or commit than its line's" spell-folder))
        (map plugins-test:message reports))
      (check-equal? (car commits) (plugins:commit 'spell))
      (check-equal? '("/home/groucho/words" "en-GB") (plugins-test:at-repl '(list (spell:dictionary-path) (spell:language)))))))

