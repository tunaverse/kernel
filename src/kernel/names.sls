(library (kernel names)
  (export module-name? prefixed-symbol plugin-imports heading-name)
  (import (chezscheme))

  (define (module-name? x)
    (and (pair? x) (list? x) (for-all symbol? x)))

  (define plugin-imports '((chezscheme) (kernel)))

  ;; The module name in (plugin name), or #f; name may be a symbol alone.
  (define (heading-name x)
    (and (list? x) (fx= (length x) 2) (eq? (car x) 'plugin)
         (let ([name (if (symbol? (cadr x)) (cdr x) (cadr x))]) (and (module-name? name) name))))

  (define (prefixed-symbol module name)
    (string->symbol
      (call-with-string-output-port
        (lambda (p)
          (let loop ([parts module])
            (display (car parts) p)
            (unless (null? (cdr parts))
              (put-char p #\/)
              (loop (cdr parts))))
          (put-char p #\:)
          (display name p))))))
