(library (plugins scripts)
  (export form-reader script-reader plugin-heading? plugin-form? plugin-form-name)
  (import (chezscheme) (lang reader) (lang language) (only (kernel names) heading-name))

  (define (plugin-heading? x) (and (heading-name x) #t))

  (define (plugin-form? x)
    (and (list? x) (fx> (length x) 2) (plugin-heading? (list-head x 2))))

  (define (plugin-form-name form) (heading-name (list-head form 2)))

  ;; Forms are read one at a time, so those before one that does not read
  ;; still run. The text before start is only counted, so that a form's
  ;; place is its place in the whole text.
  (define form-reader
    (case-lambda
      [(text path) (form-reader text path 0)]
      [(text path start)
       (define who 'form-reader)
       (unless (string? text) (assertion-violation who "not a string" text))
       (unless (string? path) (assertion-violation who "not a string" path))
       (let ([port (open-string-input-port text)]
             [sfd (make-source-file-descriptor path (open-bytevector-input-port (string->utf8 text)))])
         (if (lang-text? text)
             (let ([language (read-language port sfd)])
               (unless (language-forms-library-name language)
                 (errorf who "~a is in language ~a, which has no scripts" path (language-name language)))
               (when (fx> start (port-position port)) (set-port-position! port start))
               (let ([reader (make-annotating-reader port sfd (language-readtable language) (language-mode language))])
                 (lambda () (reader-read reader))))
             (let ([position start])
               (set-port-position! port start)
               (lambda ()
                 (let-values ([(form end) (get-datum/annotations port sfd position)])
                   (set! position end)
                   form)))))]))

  ;; A whole text that starts with (plugin name) is that plugin, so it reads
  ;; as one form.
  (define (script-reader text path)
    (let ([next (form-reader text path)] [first? #t])
      (lambda ()
        (let ([form (next)])
          (if (and first? (annotation? form) (plugin-heading? (annotation-stripped form)))
              (let ([forms (let loop () (let ([form (next)]) (if (eof-object? form) '() (cons form (loop)))))])
                (make-annotation (append (annotation-expression form) forms) (annotation-source form)
                  (append (annotation-stripped form) (map annotation-stripped forms))))
              (begin (set! first? #f) form)))))))
