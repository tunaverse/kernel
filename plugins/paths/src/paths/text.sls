(library (paths text)
  (export computer-length path? folded)
  (import (chezscheme))

  (define (letter? c) (or (char<=? #\a c #\z) (char<=? #\A c #\Z)))

  ;; A name that starts with - would reach ssh as an option.
  (define (name-char? c first?)
    (or (letter? c) (char<=? #\0 c #\9) (memv c '(#\. #\_ #\@)) (and (not first?) (char=? c #\-))))

  (define (computer-length text)
    (let ([n (string-length text)])
      (define (run i char?)
        (if (and (fx< i n) (char? (string-ref text i) i)) (run (fx+ i 1) char?) i))
      (define (colon-after start end) (and (fx> end start) (fx< end n) (char=? (string-ref text end) #\:) (fx+ end 1)))
      (if (and (fx> n 1) (char=? (string-ref text 0) #\/) (letter? (string-ref text 1)))
          (let* ([kind-end (colon-after 1 (run 1 (lambda (c i) (letter? c))))]
                 [name-end (and kind-end (colon-after kind-end (run kind-end (lambda (c i) (name-char? c (fx= i kind-end))))))])
            (if (and name-end (or (fx= name-end n) (memv (string-ref text name-end) '(#\/ #\~)))) name-end 0))
          0)))

  ;; After a computer only a name from its top is a path; ~ is something a
  ;; person types.
  (define (path? v)
    (and (string? v) (fx> (string-length v) 0) (char=? (string-ref v 0) #\/)
         (let ([n (computer-length v)])
           (or (fx= n 0) (fx= n (string-length v)) (char=? (string-ref v n) #\/)))))

  (define (parts text)
    (let loop ([i (fx- (string-length text) 1)] [end (string-length text)] [found '()])
      (cond
        [(fx< i 0) (cons (substring text 0 end) found)]
        [(char=? (string-ref text i) #\/) (loop (fx- i 1) i (cons (substring text (fx+ i 1) end) found))]
        [else (loop (fx- i 1) end found)])))

  ;; NAME, which starts with /, without . and .. as its text says, which
  ;; reads no disk, so a .. after a symbolic link leaves the link.
  (define (folded name)
    (let* ([kept (fold-left
                   (lambda (kept part)
                     (cond
                       [(member part '("" ".")) kept]
                       [(string=? part "..") (if (null? kept) kept (cdr kept))]
                       [else (cons part kept)]))
                   '() (parts name))]
           [joined (fold-left (lambda (rest part) (string-append "/" part rest)) "" kept)])
      (cond
        [(string=? joined "") "/"]
        [(char=? (string-ref name (fx- (string-length name) 1)) #\/) (string-append joined "/")]
        [else joined]))))
