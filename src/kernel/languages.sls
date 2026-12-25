(library (kernel languages)
  (export program-language shared-language)
  (import (chezscheme) (lang reader) (lang language) (only (kernel names) plugin-imports heading-name))

  (define (language-with library body)
    (language-with-scripts
      (make-s-exp-language default-readtable (read-mode chez)
        `(,@plugin-imports (only ,library ,body kernel-file-body))
        body)
      ;; Scripts are run by the plugin manager, so it says what names they
      ;; find.
      '((plugins script))
      (lambda (forms) (and (pair? forms) (heading-name (car forms))))))

  (define program-language (language-with '(kernel modules) 'kernel-file-body))
  (define shared-language (language-with '(kernel shared) 'shared-file-body)))
