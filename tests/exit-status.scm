(use-modules (srfi srfi-64))

(define (runner-exit-status . files)
  (status:exit-val (apply system* "./guile-spec" files)))

(set! test-log-to-file #f)
(test-begin "exit status")
(let ((runner (test-runner-current)))
  (test-equal "passing suite" 0
    (runner-exit-status "tests/fixtures/pass.scm"))
  (test-equal "a passing suite does not mask a failing suite" 1
    (runner-exit-status "tests/fixtures/fail.scm" "tests/fixtures/pass.scm"))
  (test-equal "unexpected exception" 1
    (runner-exit-status "tests/fixtures/error.scm"))
  (test-end "exit status")
  (exit (zero? (test-runner-fail-count runner))))
