#!kernel
(import (kernel) (test) (test-runner))

(test "the other file's home is deleted while this file still runs"
  (let ([file (getenv "ENDED_HOME")])
    (test-runner:wait-until (lambda () (file-exists? file)))
    (let ([home (call-with-input-file file read)])
      (test-runner:wait-until (lambda () (not (file-exists? home)))))))
