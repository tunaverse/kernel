(library (plugins system)
  (export known-systems host-system system-value)
  (import (chezscheme))

  (define known-systems '(linux macos ios))

  ;; The program's C was compiled for one system, while its Scheme may be
  ;; portable bytecode, whose machine type names none.
  (define host-system (string->symbol ((foreign-procedure "host_system" () string))))

  ;; iOS's C library has macOS's numbers.
  (define (system-value table)
    (cdr (assq (if (eq? host-system 'ios) 'macos host-system) table))))
