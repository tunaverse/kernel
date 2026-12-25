#!kernel
(plugin paths)
(import (prefix (paths text) text:))

(define (%check who v)
  (unless (text:path? v)
    (if (and (string? v) (fx> (text:computer-length v) 0))
        (assertion-violation who "a path of ~ has no meaning before files:expanded-path has asked its computer" v)
        (assertion-violation who "not a path, which starts with /" v))))

;; A name on this computer that reads as a path on another, as a program
;; may print, is written so that it does not.
(define (name->path name folder)
  (unless (string? name)
    (assertion-violation 'paths:name->path "not a string" name))
  (%check 'paths:name->path folder)
  (let* ([n (text:computer-length folder)]
         [folded (text:folded
                   (if (and (fx> (string-length name) 0) (char=? (string-ref name 0) #\/))
                       name
                       (string-append (substring folder n (string-length folder)) "/" name)))])
    (cond
      [(fx> n 0) (string-append (substring folder 0 n) folded)]
      [(fx> (text:computer-length folded) 0) (string-append "/." folded)]
      [else folded])))

(define (path->name path)
  (%check 'paths:path->name path)
  (let ([n (text:computer-length path)])
    (cond
      [(fx= n 0) path]
      [(fx= n (string-length path)) "/"]
      [else (substring path n (string-length path))])))

(define (computer path)
  (%check 'paths:computer path)
  (string-append (substring path 0 (text:computer-length path)) "/"))

;; What the user calls PATH's computer, as box for /ssh:box:/src, or #f for
;; this one.
(define (computer-name path)
  (%check 'paths:computer-name path)
  (let ([n (text:computer-length path)])
    (and (fx> n 0)
         (let loop ([i 1])
           (if (char=? #\: (string-ref path i)) (substring path (fx+ i 1) (fx- n 1)) (loop (fx+ i 1)))))))
