#!tuna
(import (tuna) (test) (plugins-test) (plugins process) (plugins files))

(define (who-plugin name who) (plugins-test:plugin-file name `((define (who) ,who))))

(define installed (path-parent (car (command-line))))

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

(define first-commit (plugins-test:commit! "pins" (list (who-plugin "alpha" "main 1"))))
(define branch-commit (plugins-test:commit! "pins" (list (who-plugin "alpha" "feature 1")) "feature"))
(define second-commit (plugins-test:commit! "pins" (list (who-plugin "alpha" "main 2")) "main"))
(define pins (plugins-test:remote-url "pins"))

(test "a source on a branch installs the branch's newest commit, and a pinned commit installs that one"
  (check-equal? '(("feature 1") "")
    (result (plugins-test:scenario "branch") `((source set (git ,pins) (branch "feature")) (import (tuna) (alpha))) '((alpha:who))))
  (check-equal? '(("main 1") "")
    (result (plugins-test:scenario "pinned") `((source set (git ,pins) (commit ,first-commit)) (import (tuna) (alpha))) '((alpha:who)))))

(test "a commit the repository does not hold is named, and the start goes on"
  (let* ([missing "0123456789012345678901234567890123456789"]
         [found (result (plugins-test:scenario "not-there") `((source set (git ,pins) (commit ,missing)) (import (tuna)) (use-plugin alpha)) '(1))])
    (check-equal? '(1) (car found))
    (check (plugins-test:contains? (cadr found) (format "commit ~a not found in ~a" missing pins)))))

;; A plugin whose folder holds the repository sub as a submodule at the
;; commit pinned.
(define (vendor! name sub pinned url)
  (plugins-test:commit! name (list (who-plugin name "vendoring")))
  (let ([folder (plugins-test:remote-folder name)])
    (git! folder "submodule" "add" "-q" url (format "plugins/~a/vendor" name))
    (git! (format "~a/plugins/~a/vendor" folder name) "checkout" "-q" pinned)
    (plugins-test:commit! name '())))

;; The submodule's repository has a commit after the pinned one.
(define (vendoring! name url-of)
  (let* ([sub (string-append name "-sub")]
         [pinned (plugins-test:commit! sub (list (cons "file" "pinned\n")))])
    (plugins-test:commit! sub (list (cons "file" "later\n")))
    (git! (plugins-test:remote-folder sub) "config" "uploadpack.allowReachableSHA1InWant" "true")
    (values (vendor! name sub pinned (url-of sub)) pinned)))

(define (vendor-file home name)
  (let ([tree (find (lambda (entry) (file-directory? (plugins-test:store-path home "plugins" name entry)))
                    (store-entries home "plugins" name))])
    (plugins-test:read-file (plugins-test:store-path home "plugins" name tree "vendor" "file"))))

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

(test "a submodule at a pinned commit is fetched shallow, and a moved pin is fetched into the same clone"
  (plugins-test:call-with-git-daemon
    (lambda (served)
      (let-values ([(commit pinned) (vendoring! "shallows" served)])
        (let ([home (plugins-test:scenario "shallow")] [url (served "shallows")])
          (check-equal? '(("vendoring") "")
            (result home `((source set (git ,url) (commit ,commit)) (import (tuna) (shallows))) '((shallows:who))))
          (check-equal? "pinned\n" (vendor-file home "shallows"))
          (let ([clone (repository-named home "shallows-sub")])
            (check-equal? "true" (git! clone "rev-parse" "--is-shallow-repository"))
            (check-equal? "1" (git! clone "rev-list" "--all" "--count"))
            (check-equal? pinned (git! clone "rev-parse" (format "refs/pins/~a" pinned))))
          (let ([moved (plugins-test:commit! "shallows-sub" (list (cons "file" "moved\n")))]
                [folder (plugins-test:remote-folder "shallows")])
            (git! (string-append folder "/plugins/shallows/vendor") "fetch" "-q" "origin")
            (git! (string-append folder "/plugins/shallows/vendor") "checkout" "-q" moved)
            (let ([newer (plugins-test:commit! "shallows" '())])
              (check-equal? '(("vendoring") "")
                (result home `((source set (git ,url) (commit ,newer)) (import (tuna) (shallows))) '((shallows:who))))
              (check-equal? "true" (git! (repository-named home "shallows-sub") "rev-parse" "--is-shallow-repository"))
              (check (exists (lambda (tree)
                               (let ([file (plugins-test:store-path home "plugins" "shallows" tree "vendor" "file")])
                                 (and (file-exists? file) (string=? "moved\n" (plugins-test:read-file file)))))
                             (store-entries home "plugins" "shallows"))))))))))

(test "two installs at once on one store fetch a submodule once, and both succeed"
  (plugins-test:call-with-git-daemon
    (lambda (served)
      (let-values ([(commit pinned) (vendoring! "together" served)])
        (let ([store (plugins-test:home-path "shared-store")]
              [homes (map plugins-test:scenario '("at-once-1" "at-once-2"))])
          (for-each (lambda (home)
                      (plugins-test:write-scenario-init! home
                        `((source set (git ,(served "together")) (commit ,commit)) (import (tuna) (together)) (exit))))
                    homes)
          (check-equal? '("" "") (plugins-test:run-scenarios-at-once homes store))
          (check-equal? "1" (git! (repository-in (string-append store "/repositories") "together-sub") "rev-list" "--all" "--count")))))))

(define (pin-repositories store)
  (let ([pins (string-append store "/repositories/.pins")])
    (if (file-directory? pins) pins #f)))

(define (inner-plugin who)
  (cons "src/inner.sls" (plugins-test:module-text 'inner `((define (who) ,who)))))

(test "a set that vendors a plugin leaves a line naming it all of the plugin's history, whatever branch a new repository gets here"
  (plugins-test:call-with-git-daemon
    (lambda (served)
      (let* ([older (plugins-test:commit! "inner" (list (inner-plugin "inner 1")))]
             [pinned (plugins-test:commit! "inner" (list (inner-plugin "inner 2")))])
        (plugins-test:commit! "inner" (list (inner-plugin "inner 3")))
        (git! (plugins-test:remote-folder "inner") "config" "uploadpack.allowReachableSHA1InWant" "true")
        (let ([set-line `(source set (git ,(served "outer")) (commit ,(vendor! "outer" "inner" pinned (served "inner"))))])
          (define (home-with-another-branch name)
            (let ([home (plugins-test:scenario name)])
              (plugins-test:write-file! (string-append home "/.gitconfig") "[init]\n\tdefaultBranch = trunk\n")
              home))
          (define (start-set home)
            (check-equal? '(("vendoring") "") (result home `(,set-line (import (tuna) (outer))) '((outer:who)))))
          (define (start-line home clauses who)
            (check-equal? (list (list who) "")
              (result home `((import (tuna)) (use-plugin inner (git ,(served "inner")) ,@clauses)) '((inner:who)))))
          (for-each
            (lambda (name clauses who)
              (let ([home (home-with-another-branch name)])
                (start-set home)
                (start-line home clauses who)))
            '("vendored-then-branch" "vendored-then-older")
            `(() ((commit ,older)))
            '("inner 3" "inner 1"))
          (let ([home (home-with-another-branch "line-then-vendored")])
            (start-line home '() "inner 3")
            (start-set home)
            (check-equal? #f (pin-repositories (plugins-test:store-path home)))))))))

(define (object! folder text)
  (let ([file (plugins-test:home-path "object")])
    (plugins-test:write-file! file text)
    (git! folder "hash-object" "-w" file)))

;; A tree of the entries, each (mode type hash name), which git does not
;; make of an index when two have one name.
(define (tree! folder entries)
  (let ([file (plugins-test:home-path "entries")])
    (plugins-test:write-file! file
      (apply string-append (map (lambda (entry) (apply format "~a ~a ~a\t~a\n" entry)) entries)))
    (string-append (scripted (format "git -C ~a mktree < ~a | tr -d '\\n'" (shell-quote folder) (shell-quote file))))))

;; A commit of a set holding one plugin, whose folder has the entries
;; plugin-entries gives besides its module, and whose root has those
;; root-entries gives.
(define (commit-tree! name plugin-entries root-entries)
  (let ([folder (plugins-test:remote-folder name)])
    (plugins-test:commit! name '())
    (let* ([module (object! folder (string-append "#!tuna\n(plugin " name ")\n(define (who) \"" name "\")\n"))]
           [src (tree! folder `(("100644" "blob" ,module ,(string-append name ".sls"))))]
           [plugin (tree! folder (append (plugin-entries folder) `(("040000" "tree" ,src "src"))))]
           [plugins (tree! folder `(("040000" "tree" ,plugin ,name)))]
           [root (tree! folder (append (root-entries folder) `(("040000" "tree" ,plugins "plugins"))))]
           [commit (git! folder "commit-tree" "-m" "hostile" root)])
      (git! folder "update-ref" "refs/heads/main" commit)
      commit)))

(define (no-entries folder) '())

(define (refused name commit part)
  (let* ([home (plugins-test:scenario name)]
         [found (result home
                  `((source set (git ,(plugins-test:remote-url name)) (commit ,commit)) (import (tuna)) (use-plugin ,(string->symbol name)))
                  '(1))]
         [errors (cadr found)])
    (check-equal? '(1) (car found))
    (unless (plugins-test:contains? errors part) (errorf 'refused "no ~s in ~a" part errors))
    (check-equal? '() (filter (lambda (entry) (plugins-test:contains? entry ".built"))
                        (store-entries home "plugins" name)))))

(test "a .gitmodules that cannot be read fails the install, and leaves no folder taken for whole"
  (refused "unparsed"
    (commit-tree! "unparsed" no-entries
      (lambda (folder) `(("100644" "blob" ,(object! folder "[submodule \"x\"\n\tpath = y\n") ".gitmodules"))))
    "git failed for")
  (refused "foldered"
    (commit-tree! "foldered" no-entries
      (lambda (folder) `(("040000" "tree" ,(tree! folder `(("100644" "blob" ,(object! folder "") "file"))) ".gitmodules"))))
    "git failed for"))

(test "a .gitmodules entry where the commit has no submodule is named"
  (refused "stale"
    (commit-tree! "stale" no-entries
      (lambda (folder)
        `(("100644" "blob"
           ,(object! folder "[submodule \"gone\"]\n\tpath = plugins/stale/gone\n\turl = ../gone\n") ".gitmodules"))))
    "has no submodule at plugins/stale/gone"))

(define outside (plugins-test:home-path "outside"))
(make-folders! outside)

(define (link folder target name) `("120000" "blob" ,(object! folder target) ,name))

(test "a link that points outside its folder is made as git makes it, and nothing is written through it"
  (let ([commit (commit-tree! "linker" (lambda (folder) (list (link folder outside "data"))) no-entries)]
        [home (plugins-test:scenario "linked")])
    (check-equal? '(("linker") "")
      (result home `((source set (git ,(plugins-test:remote-url "linker")) (commit ,commit)) (import (tuna) (linker))) '((linker:who))))
    (let ([tree (find (lambda (entry) (file-directory? (plugins-test:store-path home "plugins" "linker" entry)))
                      (store-entries home "plugins" "linker"))])
      (check (file-symbolic-link? (plugins-test:store-path home "plugins" "linker" tree "data"))))
    (check-equal? '() (directory-list outside))))

(test "nothing is written through a link of a tree that has a folder of the same name, and Tuna goes on"
  (let* ([commit (commit-tree! "through"
                   (lambda (folder)
                     (list (link folder outside "data")
                           `("040000" "tree" ,(tree! folder `(("100644" "blob" ,(object! folder "evil\n") "evil"))) "data")))
                   no-entries)]
         [found (result (plugins-test:scenario "through")
                  `((source set (git ,(plugins-test:remote-url "through")) (commit ,commit)) (import (tuna)) (use-plugin through)) '(1))])
    (check-equal? '(1) (car found))
    (check-equal? '() (directory-list outside))))

(test "a server whose certificate no authority signed is refused"
  (let* ([folder (plugins-test:home-path "tls")]
         [port (+ 20000 (mod (+ (get-process-id) (time-nanosecond (current-time))) 20000))]
         [file (lambda (name) (string-append folder "/" name))])
    (make-folders! folder)
    (shell "openssl" "req" "-x509" "-newkey" "rsa:2048" "-nodes" "-days" "1" "-subj" "/CN=127.0.0.1"
      "-keyout" (file "key.pem") "-out" (file "cert.pem"))
    (scripted (format "openssl s_server -accept ~a -cert ~a -key ~a -www </dev/null >~a 2>&1 & echo $! > ~a"
                port (shell-quote (file "cert.pem")) (shell-quote (file "key.pem")) (shell-quote (file "log"))
                (shell-quote (file "pid"))))
    (let ([stop (lambda ()
                  (scripted (format "p=$(cat ~a); case \"$(ps -o args= -p $p)\" in *s_server*) kill $p;; esac"
                              (shell-quote (file "pid")))))])
      (guard (c [#t (stop) (raise c)])
        (wait-until "server"
          (lambda ()
            (let-values ([(status output) (run-program "curl" (list "-sk" (format "https://127.0.0.1:~a/" port)))])
              (zero? status))))
        (let ([found (result (plugins-test:scenario "certificate")
                       `((import (tuna)) (use-plugin alpha (git ,(format "https://127.0.0.1:~a/alpha" port)))) '(1))])
          (check-equal? '(1) (car found))
          (check (plugins-test:contains? (cadr found) "certificate")))
        (stop)))))

;; Nothing listens at port 1, as with no network.
(define unreachable "https://127.0.0.1:1/set")

;; The program's folder with clones of its own, as a program carries what
;; its configuration names: each a list of the clone's address, the remote
;; it is made from, and, for one made for a commit alone, that commit.
(define (seeding-program! name clones)
  (let ([bin (plugins-test:home-path "programs" name)])
    (make-folders! (path-parent bin))
    (shell "cp" "-Rp" installed bin)
    (for-each
      (lambda (clone)
        (let* ([url (car clone)] [remote (plugins-test:remote-folder (cadr clone))]
               [seed (format "~a/repositories/~a127.0.0.1:1/~a.git" bin (if (null? (cddr clone)) "" ".pins/") (path-last url))])
          (make-folders! (path-parent seed))
          (if (null? (cddr clone))
              (shell "git" "clone" "-q" "--bare" remote seed)
              (begin
                (shell "git" "init" "-q" "--bare" seed)
                (git! seed "fetch" "-q" "--depth" "1" (string-append "file://" remote)
                  (format "~a:refs/pins/~a" (caddr clone) (caddr clone)))))
          (git! seed "config" "remote.origin.url" url)
          (git! seed "config" "remote.origin.fetch" "+refs/heads/*:refs/heads/*")))
      clones)
    bin))

(define (start-program bin home forms results)
  (let-values ([(status result errors) (plugins-test:start-program bin home forms results '())])
    (check-equal? 0 status)
    (list result errors)))

(test "a source pinned at a commit the program's clones hold, submodules too, starts with no network"
  (plugins-test:commit! "carried-sub" (list (cons "file" "vendored\n")))
  (plugins-test:commit! "carried-set" (list (who-plugin "alpha" "carried")))
  (let ([folder (plugins-test:remote-folder "carried-set")] [vendored "https://127.0.0.1:1/sub"])
    (git! folder "submodule" "add" "-q" (plugins-test:remote-url "carried-sub") "plugins/alpha/vendor")
    (git! folder "config" "-f" ".gitmodules" "submodule.plugins/alpha/vendor.url" vendored)
    (let* ([commit (plugins-test:commit! "carried-set" '())]
           [bin (seeding-program! "seeded" (list (list unreachable "carried-set") (list vendored "carried-sub")))]
           [home (plugins-test:scenario "no-network")])
      (check-equal? '(("carried") "")
        (start-program bin home `((source set (git ,unreachable) (commit ,commit)) (import (tuna) (alpha))) '((alpha:who))))
      (check-equal? "vendored\n" (vendor-file home "alpha"))
      (let ([found (start-program bin (plugins-test:scenario "no-network-unpinned")
                     `((source set (git ,unreachable)) (import (tuna)) (use-plugin alpha)) '(1))])
        (check-equal? '(1) (car found))
        (check (plugins-test:contains? (cadr found) "source set"))))))

(test "an app update's carried clones give the store the commits it lacks, with no network, and it keeps what it had"
  (vendor! "moving" "moving-sub" (plugins-test:commit! "moving-sub" (list (cons "file" "one\n")))
    (plugins-test:remote-url "moving-sub"))
  (let* ([vendored "https://127.0.0.1:1/moving-sub"] [set-url "https://127.0.0.1:1/moving"]
         [s1 (git! (plugins-test:remote-folder "moving-sub") "rev-parse" "HEAD")]
         [folder (plugins-test:remote-folder "moving")]
         [home (plugins-test:scenario "updated-app")])
    (define (start bin commit)
      (check-equal? '(("vendoring") "")
        (start-program bin home `((source set (git ,set-url) (commit ,commit)) (import (tuna) (moving))) '((moving:who)))))
    (define (seeded name sub-commit)
      (seeding-program! name (list (list set-url "moving") (list vendored "moving-sub" sub-commit))))
    (git! folder "config" "-f" ".gitmodules" "submodule.plugins/moving/vendor.url" vendored)
    (let* ([c1 (plugins-test:commit! "moving" '())]
           [old (seeded "old-app" s1)])
      (start old c1)
      (let ([s2 (plugins-test:commit! "moving-sub" (list (cons "file" "two\n")))])
        (git! (string-append folder "/plugins/moving/vendor") "fetch" "-q" "origin")
        (git! (string-append folder "/plugins/moving/vendor") "checkout" "-q" s2)
        (let* ([c2 (plugins-test:commit! "moving" '())]
               [new (seeded "new-app" s2)])
          (start new c2)
          (let ([clone (repository-in (plugins-test:store-path home "repositories") "moving-sub")])
            (check-equal? "commit" (git! clone "cat-file" "-t" s1))
            (check-equal? "commit" (git! clone "cat-file" "-t" s2))
            (git! clone "fsck" "--connectivity-only"))
          (start new c1))))))
