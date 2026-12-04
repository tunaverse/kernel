(define chez-directory (car (command-line-arguments)))
(define library-roots '("lib/chez-lang/src" "lib/chez-ansi/src" "lib/chez-log/src" "lib/chez-progress/src"))
(library-directories
  (cons '("src" . "build/obj/src")
        (map (lambda (root) (cons root (string-append "build/obj/" root))) library-roots)))
(compile-file-message #f)
(compile-file "boot/scheme-start.ss" "build/obj/boot/scheme-start.so")

(define (library-names root)
  (let walk ([dir root] [prefix '()])
    (apply append
      (map (lambda (entry)
             (let ([path (string-append dir "/" entry)])
               (cond
                 [(file-directory? path) (walk path (append prefix (list entry)))]
                 [(equal? (path-extension entry) "sls")
                  (list (map string->symbol (append prefix (list (path-root entry)))))]
                 [else '()])))
           (sort string<? (directory-list dir))))))

;; All of Tuna's libraries and those in lib go in, because a file's
;; language and the libraries a language uses, and the plugin manager's
;; progress output, must load before anything is installed and with no
;; source tree on disk.
(define roots
  (append (library-names "src") (apply append (map library-names library-roots))))

;; library-requirements needs the library's compile-time and run-time
;; information loaded, and lists only direct requirements, so walk them
;; depth first: each library lands after everything it needs. Chez's own
;; libraries have no object file and are left out.
(define ordered
  (let loop ([todo roots] [done '()])
    (cond
      [(null? todo) done]
      [(member (car todo) done) (loop (cdr todo) done)]
      [else
       (let ([lib (car todo)])
         (environment lib)
         (invoke-library lib)
         (let ([done (loop (library-requirements lib) done)])
           (loop (cdr todo)
             (if (library-object-filename lib) (append done (list lib)) done))))])))

;; The base boot files include the compiler, so Tuna can evaluate code
;; live. vfasl starts faster than plain fasl.
(apply make-boot-file "build/boot/fasl/tuna.boot" '("scheme" "petite")
  (append (map library-object-filename ordered) '("build/obj/boot/scheme-start.so")))
(vfasl-convert-file (string-append chez-directory "/petite.boot") "build/boot/petite.boot" '())
(vfasl-convert-file (string-append chez-directory "/scheme.boot") "build/boot/scheme.boot" '("petite"))
(vfasl-convert-file "build/boot/fasl/tuna.boot" "build/boot/tuna.boot" '("scheme" "petite"))
