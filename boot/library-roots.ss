;; Each folder in lib is a submodule the program is built from, so one
;; with no src has not been fetched.
(define library-roots
  (map (lambda (folder)
         (let ([root (string-append "lib/" folder "/src")])
           (unless (file-directory? root)
             (errorf 'build "~a is missing; fetch it with git submodule update --init -- lib" root))
           root))
       (sort string<? (directory-list "lib"))))

;; The program's own libraries, copied there by make.
(set! library-roots (append library-roots '("build/program/src")))
