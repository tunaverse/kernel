(define objects "build/first/plugins-cache")
(load "boot/library-roots.ss")
(library-directories
  (append (map (lambda (id) (let ([folder (string-append objects "/" id)]) (cons folder folder))) '("start" "plugins"))
          (map (lambda (root) (cons root (string-append "build/obj/" root))) (cons "src" library-roots))))

(define (object name)
  (call-with-port (open-file-input-port (library-object-filename name)) get-bytevector-all))

;; Each after what it imports, since loading one looks up what is missing.
;; load-library gives library-requirements the run-time half that
;; environment leaves out.
(define carried
  (let loop ([todo '((start))] [done '()])
    (cond
      [(null? todo) done]
      [(or (assoc (car todo) done) (not (memq (caar todo) '(start plugins)))) (loop (cdr todo) done)]
      [else
       (environment (car todo))
       (load-library (library-object-filename (car todo)))
       (loop (cdr todo)
         (append (loop (library-requirements (car todo)) done) (list (cons (car todo) (object (car todo))))))])))

(call-with-port (open-file-output-port "build/boot/carried") (lambda (port) (fasl-write (map cdr carried) port)))
(for-each (lambda (id) (system (format "rm -r ~a/~a" objects id))) '("start" "plugins"))
