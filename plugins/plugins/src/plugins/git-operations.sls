(library (plugins git-operations)
  (export
    make-git-operations git-operations?
    git-operations-clone!
    git-operations-fetch!
    git-operations-fetch-commit!
    git-operations-resolve
    git-operations-blob
    git-operations-list-tree
    git-operations-ancestor?
    git-operations-log
    git-operations-extract!
    git-operations-submodules
    git-operations-checkout!
    git-operations-gitlinks
    git-operations-submodule-update!
    git-operations-restore!
    current-git-operations
    submodule-url)
  (import (chezscheme))

  ;; A repository is named by the path of a bare clone, a working copy by
  ;; its folder. An operation raises when it cannot do what it is asked,
  ;; except where #f says there is nothing to find.
  (define-record-type git-operations
    (fields
      clone!            ; url path
      fetch!            ; path
      fetch-commit!     ; url path commit
      resolve           ; path revision -> full hash or #f
      blob              ; path revision -> the file's text or #f
      list-tree         ; path commit folder -> a list of (type hash path)
      ancestor?         ; path ancestor commit -> boolean
      log               ; path commit folder-or-#f -> a list of (hash . subject), newest first
      extract!          ; path revision folder: modes as git archive unpacked by tar gives them
      submodules        ; path commit -> a list of (path url); raises for a .gitmodules it cannot read
      checkout!         ; path folder url commit
      gitlinks          ; folder -> the paths of the working copy's submodules
      submodule-update!  ; folder path full-history: full-history is called, with why and a thunk that
                         ; fetches all of it, where the remote gives no commit alone
      restore!)          ; folder commit: the working copy and its submodules as checked out, with
                         ; nothing untracked or ignored
    (nongenerative git-operations-record)
    (sealed #t))

  (define current-git-operations (make-parameter #f))

  (define (string-prefix? prefix s)
    (let ([n (string-length prefix)])
      (and (fx<= n (string-length s)) (string=? prefix (substring s 0 n)))))

  (define (string-suffix? suffix s)
    (let ([n (string-length suffix)] [m (string-length s)])
      (and (fx<= n m) (string=? suffix (substring s (fx- m n) m)))))

  ;; A relative submodule address is relative to the address of the
  ;; repository that names it.
  (define (submodule-url url relative)
    (if (or (string-prefix? "./" relative) (string-prefix? "../" relative))
        (let loop ([base (let strip ([u url]) (if (string-suffix? "/" u) (strip (substring u 0 (fx- (string-length u) 1))) u))]
                   [rest relative])
          (cond
            [(string-prefix? "./" rest) (loop base (substring rest 2 (string-length rest)))]
            [(string-prefix? "../" rest)
             (loop (let up ([i (fx- (string-length base) 1)])
                     (cond
                       [(fx< i 0) base]
                       [(memv (string-ref base i) '(#\/ #\:)) (substring base 0 i)]
                       [else (up (fx- i 1))]))
                   (substring rest 3 (string-length rest)))]
            [else (string-append base "/" rest)]))
        relative)))
