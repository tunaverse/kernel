;; Runs under any Chez since 9.5, so that an older one can say it is the wrong one.

(define chez-floor '(10 4 1))
(define glibc-floor '(2 34))
;; GIT_TERMINAL_PROMPT, which the plugin manager sets.
(define git-floor '(2 3))
(define chez-files '("scheme.h" "libkernel.a" "liblz4.a" "libz.a" "petite.boot" "scheme.boot"))

(define failures '())

(define (fail! name needed found how)
  (set! failures
    (cons (string-append name " needed" (if needed (string-append " " needed) "") ", found " found ". " how)
          failures)))

(define (join strings last-separator)
  (let loop ([strings (cdr strings)] [text (car strings)])
    (cond
      [(null? strings) text]
      [(null? (cdr strings)) (string-append text last-separator (car strings))]
      [else (loop (cdr strings) (string-append text ", " (car strings)))])))

(define (version->string v)
  (let loop ([v (cdr v)] [text (number->string (car v))])
    (if (null? v)
        text
        (loop (cdr v) (string-append text "." (number->string (car v)))))))

(define (version-in text)
  (let ([n (string-length text)])
    (let scan ([i 0])
      (cond
        [(= i n) #f]
        [(char-numeric? (string-ref text i))
         (let digits ([i i] [part 0] [parts '()])
           (cond
             [(and (< i n) (char-numeric? (string-ref text i)))
              (digits (+ i 1) (+ (* part 10) (- (char->integer (string-ref text i)) (char->integer #\0))) parts)]
             [(and (< (+ i 1) n) (char=? (string-ref text i) #\.) (char-numeric? (string-ref text (+ i 1))))
              (digits (+ i 1) 0 (cons part parts))]
             [else (reverse (cons part parts))]))]
        [else (scan (+ i 1))]))))

(define (at-least? found floor)
  (cond
    [(null? floor) #t]
    [(null? found) (at-least? '(0) floor)]
    [(> (car found) (car floor)) #t]
    [(< (car found) (car floor)) #f]
    [else (at-least? (cdr found) (cdr floor))]))

(define (succeeds? command)
  (= 0 (system (string-append "{ " command "; } >/dev/null 2>&1"))))

(define (present? program)
  (succeeds? (string-append "command -v " program)))

(define (first-line command)
  (let-values ([(to from errors pid)
                (open-process-ports (string-append command " 2>/dev/null")
                  (buffer-mode block) (native-transcoder))])
    (close-port to)
    (let ([line (get-line from)])
      (close-port from)
      (close-port errors)
      (if (eof-object? line) "" line))))

(define (succeeds-in-scratch-folder? commands)
  (succeeds? (string-append "d=$(mktemp -d) && cd \"$d\" && (" commands "); s=$?; cd / && rm -rf \"$d\"; exit $s")))

(define (machine-ends-with? suffix)
  (let* ([machine (symbol->string (machine-type))] [n (string-length machine)] [m (string-length suffix)])
    (and (> n m) (string=? (substring machine (- n m) n) suffix))))

(define (linux?) (machine-ends-with? "le"))
(define (macos?) (machine-ends-with? "osx"))

(let ([found (call-with-values scheme-version-number list)])
  (unless (and (at-least? found chez-floor) (threaded?))
    (fail! "Chez Scheme" (string-append "threaded " (version->string chez-floor) " or later")
      (string-append (if (threaded?) "threaded " "unthreaded ") (version->string found))
      (string-append "Build Chez Scheme " (version->string chez-floor)
        " or later (https://github.com/cisco/ChezScheme/releases) and set SCHEME to its scheme."))))

(let* ([arguments (command-line-arguments)]
       [dir (and (pair? arguments) (car arguments))]
       [missing (if dir
                    (filter (lambda (f) (not (file-exists? (string-append dir "/" f)))) chez-files)
                    chez-files)])
  (unless (null? missing)
    (fail! "Chez Scheme's development files"
      (join chez-files " and ")
      (cond
        [(not dir) "no folder holding them"]
        [(equal? missing chez-files) (string-append "none of them in " dir)]
        [else (string-append "no " (join missing " or ") " in " dir)])
      (string-append "Set SCHEME to the scheme of an installed Chez Scheme " (version->string chez-floor)
        " or later; make looks for its files beside it and in ../lib/csvVERSION/MACHINE."))))

;; make links the files of the folder it found, so a scheme of another
;; machine type would build a program that cannot load its own boot files.
(let* ([arguments (command-line-arguments)]
       [dir (and (pair? arguments) (car arguments))])
  (when dir
    (let ([folder-machine (path-last dir)] [machine (symbol->string (machine-type))])
      (unless (string=? folder-machine machine)
        (fail! "Chez Scheme's machine type" folder-machine machine
          (string-append "Set SCHEME to the scheme whose development files are in " dir "."))))))

(when (linux?)
  (let ([found (begin
                 (load-shared-object #f)
                 (and (foreign-entry? "gnu_get_libc_version")
                      (version-in ((foreign-procedure "gnu_get_libc_version" () string)))))])
    (unless (and found (at-least? found glibc-floor))
      (fail! "glibc" (version->string glibc-floor) (if found (version->string found) "none")
        (string-append "Use a Linux distribution with glibc " (version->string glibc-floor) " or later.")))))

(let ([found (and (present? "git") (version-in (first-line "git --version")))])
  (unless (and found (at-least? found git-floor))
    (fail! "git" (version->string git-floor) (if found (version->string found) "none")
      (string-append "Install git " (version->string git-floor) " or later."))))

(define cc
  (let ([given (getenv "CC")])
    (if (and given (not (string=? given ""))) given "cc")))

(define cc? (present? cc))

;; The compiler is named with its path and version, since the cc first on
;; PATH may not be the one the user believes it is.
(define (cc-version) (first-line (string-append cc " --version")))

(define (cc-text)
  (let ([path (first-line (string-append "command -v " cc))] [version (cc-version)])
    (string-append (if (string=? path "") cc path)
      (if (string=? version "") "" (string-append " (" version ")")))))

(define (contains? text part)
  (let ([n (string-length text)] [m (string-length part)])
    (let loop ([i 0])
      (and (<= (+ i m) n)
           (or (string=? (substring text i (+ i m)) part) (loop (+ i 1)))))))

;; A compiler that is not Apple's may not search the macOS SDK, as Nix's
;; GCC does not, so the tools may be installed while this one fails.
(define (macos-cc-how)
  (if (or (string=? (first-line "xcrun --find cc") "") (contains? (cc-version) "Apple"))
      "Install Xcode's command-line tools: xcode-select --install."
      "It is not Apple's compiler, which searches the macOS SDK; set CC to /usr/bin/cc."))

(unless cc?
  (fail! cc #f "none"
    (cond
      [(not (string=? cc "cc")) "Set CC to an installed C compiler, or unset CC."]
      [(macos?) "Install Xcode's command-line tools: xcode-select --install."]
      [else "Install a C compiler, such as gcc or clang, as cc."])))

;; Without cc, what it assembles and links cannot be told.
(when cc?
  (unless (succeeds-in-scratch-folder? (string-append "printf x > f && printf '.incbin \"f\"\\n' > t.S && " cc " -c -I . -o t.o t.S"))
    (fail! "an assembler" #f (string-append (cc-text) ", which cannot assemble .incbin")
      (if (macos?) (macos-cc-how) "Install GNU binutils or clang.")))
  (if (macos?)
      (unless (succeeds-in-scratch-folder?
                (string-append "printf 'int main(void) { return 0; }\\n' > t.c && " cc " -o t t.c -lncurses -liconv"))
        (fail! "ncurses and iconv" #f (string-append "none: " (cc-text) " cannot link -lncurses -liconv")
          (macos-cc-how)))
      (unless (succeeds-in-scratch-folder?
                (string-append "printf 'int main(void) { return 0; }\\n' > t.c && " cc " -o t t.c -ltinfo"))
        (fail! "libtinfo development files" #f (string-append "none: " (cc-text) " cannot link -ltinfo")
          "Install ncurses's development package, such as libncurses-dev or ncurses-devel."))))

(unless (present? "tar")
  (fail! "tar" #f "none" "Install tar."))

(for-each (lambda (line) (display line (current-error-port)) (newline (current-error-port)))
  (reverse failures))
(exit (if (null? failures) 0 1))
