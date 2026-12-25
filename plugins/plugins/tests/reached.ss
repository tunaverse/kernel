#!kernel
(import (kernel) (test) (test-runner) (plugins) (plugins-test))

(define folder (plugins-test:home-path "reached"))

(define (write-module! path forms) (plugins-test:write-file! (string-append folder "/" path) (plugins-test:module-text (string->symbol (path-root (path-last path))) forms)))

(define (write-test! name text)
  (let ([path (string-append folder "/files/tests/" name)])
    (plugins-test:write-file! path text)
    path))

(write-module! "plugins/reach-low/src/reach-low.sls" '((define (low) 'low)))
(write-module! "plugins/reach-mid/src/reach-mid.sls" '((import (reach-low)) (define (mid) (reach-low:low))))
(write-module! "plugins/reach-top/src/reach-top.sls" '((import (reach-mid)) (define (top) (reach-mid:mid))))
(write-module! "plugins/reach-aside/src/reach-aside.sls" '((define (aside) 'aside)))
(write-module! "plugins/reach-aside/tests/lib/reach-aside-test.sls" '((import (reach-low)) (define (helper) (reach-low:low))))
(plugins-test:write-file! (string-append folder "/plugins/README.md") "plugins\n")

(plugins-test:at-repl `(source reached (local ,folder)))

(test "reached-by gives the plugins a file's imports reach, through every plugin they import"
  (check-equal? '(reach-low reach-mid reach-top) (plugins:reached-by (write-test! "top.ss" "(import (kernel) (reach-top))\n"))))

(test "reached-by follows a plugin's NAME-test module to the plugin, and to what the module imports"
  (check-equal? '(reach-aside reach-low) (plugins:reached-by (write-test! "helper.ss" "(import (reach-aside-test))\n"))))

(test "reached-by reads a use-plugin line and its config clause as a configuration does"
  (check-equal? '(reach-aside reach-low reach-mid)
    (plugins:reached-by (write-test! "configuration.ss" "(use-plugin reach-mid (config (import (reach-aside))))\n"))))

(test "reached-by gives no library, Chez part or module that is no plugin's, and only the file's own reach"
  (check-equal? '() (plugins:reached-by (write-test! "chez.ss" "(import (chezscheme) (no-such-module))\n"))))

(test "reached-by checks its argument"
  (check-raises assertion-violation? (plugins:reached-by 'top)))

(test "path-plugin gives the plugin whose folder in a source's folder holds a path, as a source's plugins are found"
  (check-equal? 'reach-mid (plugins:path-plugin folder "plugins/reach-mid/src/reach-mid.sls"))
  (check-equal? 'reach-aside (plugins:path-plugin folder "plugins/reach-aside/tests/lib/reach-aside-test.sls"))
  (check-equal? 'reach-mid (plugins:path-plugin folder "plugins/reach-mid"))
  (check-equal? 'reach-mid (plugins:path-plugin folder "plugins/reach-mid/deleted.txt"))
  (check-equal? #f (plugins:path-plugin folder "plugins/README.md"))
  (check-equal? #f (plugins:path-plugin folder "plugins/gone/src/gone.sls"))
  (check-equal? #f (plugins:path-plugin folder "files/tests/top.ss"))
  (check-equal? #f (plugins:path-plugin folder "README.md")))

(test "path-plugin checks its arguments"
  (check-raises assertion-violation? (plugins:path-plugin 'folder "plugins/reach-mid"))
  (check-raises assertion-violation? (plugins:path-plugin folder (string-append folder "/plugins/reach-mid"))))
