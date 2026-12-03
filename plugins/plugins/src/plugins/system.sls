(library (plugins system)
  (export known-systems host-system system-value)
  (import (chezscheme))

  (define known-systems '(linux macos))

  ;; The manager knows the numbers of its locks only for these machine
  ;; types.
  (define host-system
    (case (machine-type)
      [(ta6le tarm64le) 'linux]
      [(ta6osx tarm64osx) 'macos]
      [else (errorf 'plugins "Tuna does not run on machine type ~a" (machine-type))]))

  (define (system-value table) (cdr (assq host-system table))))
