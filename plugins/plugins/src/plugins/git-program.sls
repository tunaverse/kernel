(library (plugins git-program)
  (export make-git-program-operations)
  (import (chezscheme) (plugins git-operations) (plugins process))

  ;; While an install runs the main thread waits for git, so neither git
  ;; nor ssh may wait for an answer on Tuna's terminal: ssh reads the
  ;; terminal itself, not its input, and fails at once when its asking
  ;; program is told to be false.
  (define no-prompts '("GIT_TERMINAL_PROMPT=0" "SSH_ASKPASS=false" "SSH_ASKPASS_REQUIRE=force"))

  (define (run-git arguments)
    (run-program "env" (append no-prompts (cons "git" arguments))))

  (define (lines text)
    (filter (lambda (line) (not (string=? line "")))
      (let loop ([p (open-string-input-port text)])
        (let ([line (get-line p)])
          (if (eof-object? line) '() (cons line (loop p)))))))

  (define (last-line text)
    (let ([all (lines text)])
      (if (null? all) "" (car (last-pair all)))))

  ;; The manager names the repository; git's last words say why.
  (define (git . arguments)
    (let-values ([(status output) (run-git arguments)])
      (unless (eqv? status 0)
        (errorf 'git "~a" (last-line output)))
      output))

  (define (trimmed s)
    (let loop ([end (string-length s)])
      (if (and (fx> end 0) (char-whitespace? (string-ref s (fx- end 1))))
          (loop (fx- end 1))
          (substring s 0 end))))

  (define (string-prefix? prefix s)
    (let ([n (string-length prefix)])
      (and (fx<= n (string-length s)) (string=? prefix (substring s 0 n)))))

  (define (string-suffix? suffix s)
    (let ([n (string-length suffix)] [m (string-length s)])
      (and (fx<= n m) (string=? suffix (substring s (fx- m n) m)))))

  (define (index-of c s)
    (let loop ([i 0])
      (cond
        [(fx= i (string-length s)) i]
        [(char=? (string-ref s i) c) i]
        [else (loop (fx+ i 1))])))

  (define (after c s)
    (let ([i (index-of c s)])
      (if (fx= i (string-length s)) "" (substring s (fx+ i 1) (string-length s)))))

  (define (before c s) (substring s 0 (index-of c s)))

  (define (follow-heads! path)
    (git "-C" path "config" "remote.origin.fetch" "+refs/heads/*:refs/heads/*"))

  (define (clone! url path)
    (git "clone" "--quiet" "--bare" url path)
    (follow-heads! path))

  (define (fetch! path)
    (git "-C" path "fetch" "--quiet" "--prune" "--tags" "origin"))

  (define (shallow? path) (file-exists? (string-append path "/shallow")))

  ;; The commit is given a ref, so a later collection of garbage keeps it. A
  ;; clone that holds its history is never made shallow. A remote may refuse
  ;; a commit that no branch or tag ends at, so the history is fetched then.
  (define (fetch-commit! url path commit)
    (define new? (not (file-exists? (string-append path "/HEAD"))))
    (when new?
      (git "init" "--quiet" "--bare" path)
      (git "-C" path "config" "remote.origin.url" url)
      (follow-heads! path))
    (let-values ([(status output)
                  (run-git (append (list "-C" path "fetch" "--quiet" "--no-tags")
                             (if (or new? (shallow? path)) '("--depth" "1") '())
                             (list "origin" (format "~a:refs/pins/~a" commit commit))))])
      (unless (eqv? status 0)
        (apply git "-C" path "fetch" "--quiet" "--tags"
          (append (if (shallow? path) '("--unshallow") '()) '("origin" "+refs/heads/*:refs/heads/*"))))))

  (define (resolve path revision)
    (let-values ([(status output) (run-git (list "-C" path "rev-parse" "--quiet" "--verify" revision))])
      (and (eqv? status 0) (trimmed output))))

  (define (blob path revision)
    (let-values ([(status output) (run-git (list "-C" path "cat-file" "blob" revision))])
      (and (eqv? status 0) output)))

  (define (list-tree path commit folder)
    (map (lambda (line)
           (let* ([fields (before #\tab line)] [rest (after #\space fields)])
             (list (string->symbol (before #\space rest)) (after #\space rest) (after #\tab line))))
         (lines (git "-C" path "ls-tree" "-r" "-t" "--full-tree" commit "--" folder))))

  (define (ancestor? path ancestor commit)
    (let-values ([(status output) (run-git (list "-C" path "merge-base" "--is-ancestor" ancestor commit))])
      (eqv? status 0)))

  (define (commit-log path commit folder)
    (map (lambda (line) (cons (before #\space line) (after #\space line)))
         (lines (apply git "-C" path "log" "--format=%H %s" commit (if folder (list "--" folder) '())))))

  (define (extract! path revision folder)
    (let ([archive (string-append folder ".tar")])
      (guard (c [#t (delete-file archive #f) (raise c)])
        (git "-C" path "archive" "--format=tar" "-o" archive revision)
        (let-values ([(status output) (run-program "tar" (list "-xf" archive "-C" folder))])
          (unless (eqv? status 0)
            (errorf 'extract! "tar failed: ~a" output))))
      (delete-file archive #f)))

  (define (submodules path commit)
    (let ([file (string-append commit ":.gitmodules")])
      (let-values ([(status output) (run-git (list "-C" path "cat-file" "-e" file))])
        (if (not (eqv? status 0))
            '()
            (let ([config (list "-C" path "config" "--blob" file)])
              ;; --get-regexp exits 1 for a file it cannot read as for one
              ;; that names nothing; --list tells them apart.
              (let-values ([(status output) (run-git (append config '("--list")))])
                (unless (eqv? status 0)
                  (errorf 'git ".gitmodules: ~a" (last-line output))))
              (let-values ([(status output)
                            (run-git (append config '("--get-regexp" "^submodule\\..*\\.(path|url)$")))])
                (unless (memv status '(0 1))
                  (errorf 'git ".gitmodules: ~a" (last-line output)))
                (let ([entries (map (lambda (line) (cons (before #\space line) (after #\space line))) (lines output))])
                  (filter values
                    (map (lambda (entry)
                           (let ([key (car entry)])
                             (and (string-suffix? ".path" key)
                                  (let ([url (assoc (string-append (substring key 0 (fx- (string-length key) 5)) ".url") entries)])
                                    (and url (list (cdr entry) (cdr url)))))))
                         entries)))))))))

  (define (checkout! path folder url commit)
    (git "clone" "--quiet" "--no-checkout" path folder)
    (git "-C" folder "remote" "set-url" "origin" url)
    (git "-C" folder "checkout" "--quiet" "--detach" commit))

  (define (gitlinks folder)
    (filter values
      (map (lambda (line) (and (string-prefix? "160000 " line) (after #\tab line)))
           (lines (git "-C" folder "ls-files" "--stage")))))

  ;; A clone can fail after it began, so the remote is blamed only on git's
  ;; message that the direct fetch of the commit failed; translated, that
  ;; message is taken for any other failure.
  (define (submodule-update! folder path full-history)
    (let-values ([(status output)
                  (run-git (list "-C" folder "submodule" "--quiet" "update" "--init" "--depth" "1" "--" path))])
      (unless (eqv? status 0)
        (let ([inside (string-append folder "/" path)])
          (unless (file-exists? (string-append inside "/.git"))
            (errorf 'git "~a" (last-line output)))
          (full-history
            (if (exists (lambda (line) (string-suffix? "Direct fetching of that commit failed." line)) (lines output))
                "its remote refused a shallow fetch"
                "a shallow fetch failed")
            (lambda ()
              (git "-C" inside "fetch" "--quiet" "--unshallow" "--tags" "origin" "+refs/heads/*:refs/remotes/origin/*")
              (git "-C" folder "submodule" "--quiet" "update" "--" path)))))))

  (define (restore! folder commit)
    (git "-C" folder "reset" "--quiet" "--hard" commit)
    (git "-C" folder "clean" "--quiet" "-ffdx")
    (git "-C" folder "submodule" "--quiet" "update" "--force" "--recursive" "--no-fetch")
    (git "-C" folder "submodule" "--quiet" "foreach" "--recursive" "git clean --quiet -ffdx"))

  (define (make-git-program-operations)
    (make-git-operations
      clone! fetch! fetch-commit! resolve blob list-tree ancestor? commit-log extract! submodules checkout! gitlinks
      submodule-update! restore!)))
