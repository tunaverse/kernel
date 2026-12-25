;; Its arguments are programs that run before start loads, as one that gives
;; the plugin manager what only this program has.
(define objects "build/first/plugins-cache")
(load "boot/library-roots.ss")
(library-directories
  (append (map (lambda (id) (let ([folder (string-append objects "/" id)]) (cons folder folder))) '("start" "plugins"))
          (map (lambda (root) (cons root (string-append "build/obj/" root))) (cons "src" library-roots))
          (list (cons "plugins/plugins/src" (string-append objects "/plugins")))))
(compile-imported-libraries #t)
(optimize-level 2)
(generate-inspector-information #f)
(compile-file-message #f)

(define (file-bytes path)
  (call-with-port (open-file-input-port path) get-bytevector-all))

(define (object name) (file-bytes (library-object-filename name)))

(define programs
  (map (lambda (source)
         (let ([compiled (string-append objects "/" (path-root (path-last source)) ".program")])
           (compile-program source compiled)
           (let ([bytes (file-bytes compiled)])
             (delete-file compiled)
             (cons source bytes))))
       (command-line-arguments)))

(define (program-imports source)
  (cdr (call-with-input-file source read)))

;; Each after what it imports, since loading one looks up what is missing.
;; load-library gives library-requirements the run-time half that
;; environment leaves out.
(define carried
  (let loop ([todo (cons '(start) (apply append (map program-imports (command-line-arguments))))] [done '()])
    (cond
      [(null? todo) done]
      [(or (assoc (car todo) done) (not (memq (caar todo) '(start plugins)))) (loop (cdr todo) done)]
      [else
       (environment (car todo))
       (load-library (library-object-filename (car todo)))
       (loop (cdr todo)
         (append (loop (library-requirements (car todo)) done) (list (cons (car todo) (object (car todo))))))])))

(call-with-port (open-file-output-port "build/boot/carried")
  (lambda (port) (fasl-write (map cdr (append carried programs)) port)))
(for-each (lambda (id) (system (format "rm -r ~a/~a" objects id))) '("start" "plugins"))
