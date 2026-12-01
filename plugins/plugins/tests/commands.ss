(import (tuna) (test) (test-runner) (plugins) (options) (plugins-test) (plugins-test remotes))

(define spell-commits (plugins-test/remotes:commits "spell"))
(define plugins-folder (plugins-test:home-path ".local" "share" "tuna" "plugins"))

(define (line-of id)
  (call-with-input-file (plugins-test:configuration-path)
    (lambda (p)
      (let loop ()
        (let ([form (read p)])
          (cond
            [(eof-object? form) #f]
            [(and (pair? form) (eq? (car form) 'use-plugin) (eq? (cadr form) id)) form]
            [else (loop)]))))))

(define (lines)
  (call-with-input-file (plugins-test:configuration-path)
    (lambda (p)
      (let loop ()
        (let ([form (read p)])
          (cond
            [(eof-object? form) '()]
            [(and (pair? form) (eq? (car form) 'use-plugin)) (cons form (loop))]
            [else (loop)]))))))

(plugins-test:write-file! (string-append plugins-folder "/greet/src/greet.sls") (plugins-test:module-text '((define (text) "hello"))))

(define head
  (format "(import (tuna) (options))\n(use-plugin spell (git ~s) (commit ~s))\n(options:set! spell:language \"en-GB\")\n(define spell:dictionary-path (lambda () \"/home/groucho/words\"))\n(use-plugin sources (git ~s))\n(use-plugin compat)\n(use-plugin consult)\n(use-plugin embark)\n(use-plugin embark-consult)"
    (plugins-test/remotes:url "spell") (plugins-test:short (car spell-commits)) (plugins-test/remotes:url "sources")))
(define tail "\n(define after-lines #t)\n")

(plugins-test:write-file! (plugins-test:configuration-path) (string-append head tail))
(define first-reports (test-runner:reports-during plugins:load-configuration!))

(test "at start the line installs its plugin at the line's commit, and the configuration sets and overrides its definitions, with no report"
  (check-equal? '() first-reports)
  (check-equal? (car spell-commits) (plugins:commit 'spell))
  (check-equal? '("/home/groucho/words" "en-GB") (plugins-test:at-repl '(list (spell:dictionary-path) (spell:language))))
  (check-equal? '(((init) override) ((spell) define)) (plugins-test:changes-of spell:dictionary-path))
  (check-equal? '(((init) "en-GB")) (plugins-test:at-repl '(options:settings spell:language))))

(test "a plugin may be a folder of another plugin's repository, installed at the newest commit"
  (check-equal? '("newest" #t) (plugins-test:at-repl '(list (embark-consult:version) (embark:integrated))))
  (check-equal? '(spell sources compat consult embark embark-consult greet) (plugins:installed)))

(define vertico-line `(use-plugin vertico (git ,(plugins-test/remotes:url "vertico"))))

(test "install! writes its line after the last line with the full commit, keeps the rest of the file, and loads nothing"
  (plugins:install! vertico-line)
  (check-equal? (format "~a\n~s~a" head (append vertico-line (list (list 'commit (car (plugins-test/remotes:commits "vertico"))))) tail)
    (plugins-test:read-file (plugins-test:configuration-path)))
  (check (memq 'vertico (plugins:installed)))
  (check (not (member '(vertico) (loaded-modules)))))

(test "install! refuses a plugin the configuration has a line for"
  (check-equal? "the configuration has a line for the plugin" (plugins-test:raised-message (lambda () (plugins:install! vertico-line)))))

(test "a line typed at the REPL loads its plugin"
  (plugins-test:at-repl '(use-plugin vertico))
  (check-equal? 10 (plugins-test:at-repl '(vertico:count))))

(test "update! checks out the newest commit and writes it into the line, and loads nothing, so the running code changes when Tuna restarts"
  (let ([loads '()])
    (define (note-load next name) (set! loads (cons name loads)) (next name))
    (advice-add! module-loaded note-load)
    (plugins:update! 'spell)
    (advice-remove! module-loaded note-load)
    (check-equal? '() loads))
  (check-equal? (cadr spell-commits) (plugins:commit 'spell))
  (check-equal? `(use-plugin spell (git ,(plugins-test/remotes:url "spell")) (commit ,(cadr spell-commits))) (line-of 'spell))
  (check-equal? "/home/groucho/words" (plugins-test:at-repl '(spell:dictionary-path)))
  (plugins:update! 'spell (plugins-test:short (car spell-commits)))
  (check-equal? (car spell-commits) (plugins:commit 'spell)))

(test "a line with no source gets only its commit, and still takes its source from the index"
  (plugins:update! 'compat (plugins-test:short (car (plugins-test/remotes:commits "compat"))))
  (check-equal? `(use-plugin compat (commit ,(car (plugins-test/remotes:commits "compat")))) (line-of 'compat))
  (check-equal? "compat buffer" (plugins-test:at-repl '(consult:buffer))))

(test "remove! comments out the plugin's line, and a plugin whose modules are loaded keeps its folder and runs until Tuna restarts"
  (plugins:remove! 'vertico)
  (check-equal? #f (line-of 'vertico))
  (check (memq 'vertico (plugins:installed)))
  (check (file-exists? (string-append plugins-folder "/vertico")))
  (check-equal? 10 (plugins-test:at-repl '(vertico:count))))


(test "remove-unused! deletes only the plugins with no line none of whose modules is loaded"
  (plugins:remove-unused!)
  (check-equal? '(spell sources compat consult embark embark-consult vertico) (plugins:installed))
  (check-equal? '("compat" "compat.installed" "consult" "consult.installed" "embark" "embark-consult" "embark-consult.installed"
                  "embark.installed" "sources" "sources.installed" "spell" "spell.installed" "vertico" "vertico.installed")
    (sort string<? (directory-list plugins-folder))))

(test "an import never installs: one no root answers raises"
  (check-equal? "library ~s not found"
    (guard (c [(message-condition? c) (condition-message c)]) (plugins-test:at-repl '(import (nowhere))))))

(test "the commands check their arguments"
  (check-equal? "not installed" (plugins-test:raised-message (lambda () (plugins:update! 'kill-ring))))
  (check-equal? "not installed" (plugins-test:raised-message (lambda () (plugins:remove! 'nothing))))
  (check-equal? "not a use-plugin line" (plugins-test:raised-message (lambda () (plugins:install! 'vertico)))))
