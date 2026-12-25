#!tuna
(import (tuna) (test) (plugins-test) (plugins process) (plugins files))

(define (who-plugin name who) (plugins-test:plugin-file name `((define (who) ,who))))

(define (git! . arguments) (apply plugins-test:git! arguments))

(define (shell program . arguments)
  (let-values ([(status output) (run-program program arguments)])
    (unless (eqv? status 0) (errorf 'shell "~a ~s: ~a" program arguments output))
    output))

(define (scripted script) (shell "sh" "-c" script))

(define (wait-until what found?)
  (let loop ([left 2000])
    (cond
      [(found?) (void)]
      [(= left 0) (errorf 'wait-until "no ~a" what)]
      [else (plugins-test:pause 10000000) (loop (- left 1))])))

(define (start home forms) (plugins-test:start-scenario home forms '()))

(define (install home) (plugins-test:run-scenario home '("--install")))

(define (result home forms results)
  (let-values ([(status result errors) (plugins-test:start-scenario home forms results)])
    (check-equal? 0 status)
    (list result errors)))

(define (store-entries home . parts)
  (let ([folder (apply plugins-test:store-path home parts)])
    (if (file-directory? folder) (directory-list folder) '())))

(define (leftovers home)
  (filter (lambda (entry) (plugins-test:contains? entry ".new-"))
    (let walk ([folder (plugins-test:store-path home "repositories")])
      (if (file-directory? folder)
          (apply append (map (lambda (entry) (cons entry (walk (string-append folder "/" entry)))) (directory-list folder)))
          '()))))

(plugins-test:commit! "pins" (list (who-plugin "alpha" "feature 1")) "feature")
(plugins-test:commit! "pins" (list (who-plugin "alpha" "main 2")) "main")
(define pins (plugins-test:remote-url "pins"))

(define (vendor! name sub pinned url)
  (plugins-test:commit! name (list (who-plugin name "vendoring")))
  (let ([folder (plugins-test:remote-folder name)])
    (git! folder "submodule" "add" "-q" url (format "plugins/~a/vendor" name))
    (git! (format "~a/plugins/~a/vendor" folder name) "checkout" "-q" pinned)
    (plugins-test:commit! name '())))

(define (repository-in folder name)
  (let walk ([folder folder])
    (exists (lambda (entry)
              (let ([path (string-append folder "/" entry)])
                (cond
                  [(string=? entry (string-append name ".git")) path]
                  [(file-directory? path) (walk path)]
                  [else #f])))
            (directory-list folder))))

(define (repository-named home name) (repository-in (plugins-test:store-path home "repositories") name))

(define (descendants-script pid)
  (format "all=$(ps -A -o pid= -o ppid= | awk -v root=~a '{ parent[$1] = $2 } END { n = 1; found[1] = root; for (i = 1; i <= n; i++) for (p in parent) if (parent[p] == found[i]) found[++n] = p; for (i = 1; i <= n; i++) print found[i] }')" pid))

;; An install in the background, which end! kills with all it started, as
;; a phone ends an app.
(define (begin-install! home)
  (let ([pid-file (string-append home "/tmp/pid")] [program (car (command-line))])
    (when (file-exists? pid-file) (delete-file pid-file))
    (scripted (format "cd ~a || exit 1; env~{ -u ~a~}~{ ~a~} ~a --install </dev/null >tmp/output 2>tmp/errors & echo $! > ~a"
                (shell-quote home)
                (map car (filter (lambda (entry) (not (cdr entry))) (plugins-test:scenario-environment home #f '())))
                (map (lambda (entry) (shell-quote (format "~a=~a" (car entry) (cdr entry))))
                     (filter cdr (plugins-test:scenario-environment home #f '())))
                (shell-quote program) (shell-quote pid-file)))
    (lambda ()
      (let ([pid (scripted (format "tr -d '\\n' < ~a" (shell-quote pid-file)))])
        (scripted (format "case \"$(ps -o args= -p ~a)\" in *--install) ~a; kill -KILL $all;; *) exit 1;; esac"
                    pid (descendants-script pid)))))))

;; The server sends the start of a pack and then nothing while the file
;; stalled is there, so a fetch is in the middle for as long as it is.
(define stalled (plugins-test:home-path "stalled"))
(define reached (plugins-test:home-path "reached"))
(define hook (plugins-test:home-path "hook"))
(define server-config (plugins-test:home-path "server-config"))

(plugins-test:write-file! hook
  (format "#!/bin/sh\nif [ -e ~a ]; then \"$@\" | head -c 100; : > ~a; while [ -e ~a ]; do sleep 0.05; done; exit 1; fi\nexec \"$@\"\n"
    stalled reached stalled))
(chmod hook #o755)
(plugins-test:write-file! server-config (format "[uploadpack]\n\tpackObjectsHook = ~a\n" hook))

;; Text no compression makes short, so the pack is longer than what the
;; server sends before it stalls.
(define noise
  (call-with-string-output-port
    (lambda (p) (let loop ([i 0]) (when (< i 4000) (put-char p (integer->char (+ 33 (random 90)))) (loop (+ i 1)))))))

(define (kill-while-stalled! home)
  (plugins-test:write-file! stalled "")
  (when (file-exists? reached) (delete-file reached))
  (let ([end! (begin-install! home)])
    (wait-until "stalled fetch" (lambda () (file-exists? reached)))
    (end!)
    (delete-file stalled)
    ;; The server's side ends before the next fetch.
    (plugins-test:pause 300000000)))

(test "an app ended in the middle of a clone and of a fetch starts again and finishes both"
  (plugins-test:call-with-git-daemon (list (string-append "GIT_CONFIG_GLOBAL=" server-config))
    (lambda (served)
      (let ([first (plugins-test:commit! "ended" (list (who-plugin "alpha" "ended 1") (cons "noise" noise)))]
            [home (plugins-test:scenario "ended")])
        (plugins-test:write-scenario-init! home
          `((source set (git ,(served "ended")) (commit ,first)) (import (tuna) (alpha)) (exit)))
        (kill-while-stalled! home)
        (check-equal? '(("ended 1") "")
          (result home `((source set (git ,(served "ended")) (commit ,first)) (import (tuna) (alpha))) '((alpha:who))))
        (check-equal? '() (leftovers home))
        (let ([second (plugins-test:commit! "ended" (list (who-plugin "alpha" "ended 2") (cons "noise" (string-append noise noise))))])
          (plugins-test:write-scenario-init! home
            `((source set (git ,(served "ended")) (commit ,second)) (import (tuna) (alpha)) (exit)))
          (kill-while-stalled! home)
          (check-equal? '(("ended 2") "")
            (result home `((source set (git ,(served "ended")) (commit ,second)) (import (tuna) (alpha))) '((alpha:who))))
          (check-equal? '() (leftovers home)))))))

(test "an app ended while a plugin's folder is being filled fills it whole at the next start"
  (let ([folder (plugins-test:remote-folder "large")])
    (plugins-test:commit! "large" (list (who-plugin "large" "large")))
    (make-folders! (string-append folder "/plugins/large/data"))
    (do ([i 0 (+ i 1)]) ((= i 20000))
      (call-with-output-file (format "~a/plugins/large/data/~5,'0d" folder i) (lambda (p) (write i p))))
    (let* ([commit (plugins-test:commit! "large" '())]
           [home (plugins-test:scenario "large")]
           [forms `((source set (git ,(plugins-test:remote-url "large")) (commit ,commit)) (import (tuna) (large)))])
      (plugins-test:write-scenario-init! home (append forms '((exit))))
      (let ([end! (begin-install! home)])
        ;; The first file of the folder is there while the others are
        ;; written.
        (scripted (format "i=0; until ls ~a/*/data/00000 >/dev/null 2>&1; do sleep 0.005; i=$((i+1)); [ $i -lt 4000 ] || exit 1; done"
                    (shell-quote (plugins-test:store-path home "plugins" "large"))))
        (end!))
      (check-equal? '() (filter (lambda (entry) (plugins-test:contains? entry ".built"))
                          (store-entries home "plugins" "large")))
      (check-equal? '(("large" 20000) "")
        (result home forms
          `((large:who)
            (length (directory-list (string-append ,(plugins-test:store-path home "plugins" "large") "/"
                                      (find (lambda (e) (file-directory? (string-append ,(plugins-test:store-path home "plugins" "large") "/" e)))
                                            (directory-list ,(plugins-test:store-path home "plugins" "large")))
                                      "/data")))))))))

(test "a lock a killed writer left in a clone is cleared where Tuna's writers end with it, and else git's failure is reported"
  (let ([first (plugins-test:commit! "locked" (list (who-plugin "alpha" "locked 1")))]
        [home (plugins-test:scenario "locked")]
        [url (plugins-test:remote-url "locked")])
    (result home `((source set (git ,url) (commit ,first)) (import (tuna) (alpha))) '((alpha:who)))
    (plugins-test:write-file! (string-append (repository-named home "locked") "/refs/heads/main.lock") "")
    (let ([second (plugins-test:commit! "locked" (list (who-plugin "alpha" "locked 2")))])
      (if plugins-test:program-runs-git?
          (check (plugins-test:contains?
                   (cadr (result home `((source set (git ,url) (commit ,second)) (import (tuna)) (use-plugin alpha)) '(1)))
                   "source set: git failed"))
          ;; The first start after the lock, since a failed fetch still leaves
          ;; the commit for the next.
          (check-equal? '(("locked 2") "")
            (result home `((source set (git ,url) (commit ,second)) (import (tuna) (alpha))) '((alpha:who))))))))
