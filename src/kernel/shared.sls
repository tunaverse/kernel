(library (kernel shared)
  (export shared-file-body kernel-file-body)
  (import (chezscheme) (kernel modules))

  ;; What the plugin manager finds in Chez's record of a compile it cannot
  ;; place, and a tool that only expands the file has no such record, so an
  ;; import written at the top of the file is judged here too.
  (define-syntax shared-file-body
    (lambda (x)
      (define (check spec)
        (let* ([name (import-spec-library (syntax->datum spec))]
               [reason (and name (module-name? name) (unshared-reason name))])
          (when reason
            (syntax-violation 'import (format "a #!kernel file cannot import ~s: ~a" name reason) spec))))
      (syntax-case x ()
        [(k name . forms)
         (begin
           (for-each
             (lambda (form)
               (syntax-case form ()
                 [(i spec ...) (eq? (syntax->datum #'i) 'import) (for-each check #'(spec ...))]
                 [_ (void)]))
             (syntax->list #'forms))
           ;; The file's own context, which its definitions and imports take.
           (with-syntax ([body (datum->syntax #'k 'kernel-file-body)])
             #'(body name . forms)))]))))
