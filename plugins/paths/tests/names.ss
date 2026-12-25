#!kernel
(import (kernel) (test) (paths))

(test "a name becomes a path on its folder's computer"
  (check-equal? "/ssh:box:/etc/profile" (paths:name->path "/etc/profile" "/ssh:box:/src/"))
  (check-equal? "/ssh:box:/src/lib/a.c" (paths:name->path "lib/a.c" "/ssh:box:/src/"))
  (check-equal? "/src/a.c" (paths:name->path "./a.c" "/src"))
  (check-equal? "/ssh:box:/a/" (paths:name->path "a/" "/ssh:box:")))

(test ".. stops at the top of the folder's computer"
  (check-equal? "/ssh:box:/" (paths:name->path "../../.." "/ssh:box:/src/"))
  (check-equal? "/ssh:box:/x" (paths:name->path "/../x" "/ssh:box:/src/")))

(test "a name brings in no computer"
  (check-equal? "/ssh:box:/ssh:evil:/x" (paths:name->path "/ssh:evil:/x" "/ssh:box:/src/"))
  (check-equal? "/./ssh:evil:/x" (paths:name->path "/ssh:evil:/x" "/src/"))
  (check-equal? "/" (paths:computer (paths:name->path "/ssh:evil:/x" "/src/"))))

(test "a path's name and computer"
  (check-equal? '("/src/a.c" "/" "/src/a.c") (map paths:path->name '("/ssh:box:/src/a.c" "/ssh:box:" "/src/a.c")))
  (check-equal? '("/ssh:box:/" "/ssh:box:/" "/" "/") (map paths:computer '("/ssh:box:/src/a.c" "/ssh:box:" "/src/a.c" "/a:b/c")))
  (check-equal? "/" (paths:computer "/ssh:-oProxyCommand=x:/a")))

(test "what is not a path raises"
  (check-raises assertion-violation? (paths:computer "a.c"))
  (check-raises assertion-violation? (paths:path->name "/ssh:box:~/a"))
  (check-raises assertion-violation? (paths:name->path "a" "~/x")))

(test "a computer has the name the user gives it, and this one has none"
  (check-equal? '("box" "me@box" #f) (map paths:computer-name '("/ssh:box:/src/a.c" "/ssh:me@box:" "/src/a:b.c"))))
