#lang racket/base
;; The smoke-check registry (rackmac/smoke-registry.rkt): features add the checks a bundled app needs, since
;; smoke.rkt is private (fast path §4, Export). Export's pandoc.rkt joins with "pandoc".
(require rackunit racket/list
         "../rackmac/smoke-registry.rkt" "../rackmac/owner.rkt"
         (only-in "../rackmac/ext/export/pandoc.rkt" pandoc-status))

(test-case "pandoc.rkt registers its check, and it answers as the smoke prints it"
  (check-true (smoke-check-registered? "pandoc"))
  (define r (assoc "pandoc" (run-registered-smoke-checks)))
  (check-equal? (length r) 3)
  (check-equal? (second r) (and (eq? 'ok (car (pandoc-status))) (absolute-path? (cadr (pandoc-status)))))
  (check-true (string? (third r))))

(test-case "a check an extension registers goes when it unloads; the others stay"
  (define before (smoke-check-names))
  (define ext (make-extension "smoke-probe"))
  (parameterize ([current-extension ext])
    (register-smoke-check! "probe" (lambda () (list #t "fine"))))
  (check-equal? (smoke-check-names) (append before '("probe")))
  (check-equal? (assoc "probe" (run-registered-smoke-checks)) '("probe" #t "fine"))
  (check-equal? (hash-ref (extension-counts ext) 'smoke-check 0) 1)
  (unload-extension! ext)
  (check-equal? (smoke-check-names) before)
  (check-false (smoke-check-registered? "probe")))

(test-case "a check that raises, or answers wrongly, fails with a reason instead of stopping the smoke"
  (define ext (make-extension "smoke-bad"))
  (parameterize ([current-extension ext])
    (register-smoke-check! "raises" (lambda () (error 'probe "broken")))
    (register-smoke-check! "wrong" (lambda () 'yes)))
  (define rs (run-registered-smoke-checks))
  (check-equal? (take (assoc "raises" rs) 2) '("raises" #f))
  (check-regexp-match #rx"broken" (third (assoc "raises" rs)))
  (check-equal? (take (assoc "wrong" rs) 2) '("wrong" #f))
  (unload-extension! ext)
  (check-false (smoke-check-registered? "raises")))

(test-case "registering a name again replaces the check in its place"
  (define ext (make-extension "smoke-twice"))
  (parameterize ([current-extension ext])
    (register-smoke-check! "twice" (lambda () (list #f "first")))
    (register-smoke-check! "twice" (lambda () (list #t "second"))))
  (check-equal? (length (filter (lambda (n) (equal? n "twice")) (smoke-check-names))) 1)
  (check-equal? (assoc "twice" (run-registered-smoke-checks)) '("twice" #t "second"))
  (unload-extension! ext)
  (check-false (smoke-check-registered? "twice")))
