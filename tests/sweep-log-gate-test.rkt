#lang racket/base
;; tools/sweep.rkt's log gate (wave 3, 2026-12-17): a test file that exits 0 still fails the sweep
;; when its log holds Racket's "send: no such method" error, since run-hook and the event loop print
;; an exception and go on. Here: log-problems on log text, and a real sweep of a file whose hook makes
;; a send of a method its object lacks.
(require rackunit racket/runtime-path racket/file racket/system racket/port racket/string
         (only-in "../tools/sweep.rkt" log-problems))

(define-runtime-path sweep "../tools/sweep.rkt")
(define-runtime-path hook "../rackmac/hook.rkt")

(test-case "log-problems names the method and class of each no-such-method error"
  (check-equal? (log-problems "") '())
  (check-equal? (log-problems "raco test: \"x.rkt\"\n3 tests passed\n") '())
  (check-equal? (log-problems "buffers-changed: send: no such method\n  method name: insert\n  class name: buffer%\nok\n")
                '("insert on buffer% (log line 1)"))
  (check-equal? (length (log-problems (string-append "a\nsend: no such method\n  method name: lock\n  class name: c%\n"
                                                     "b\nx: send: no such method\n  method name: erase\n  class name: d%\n")))
                2)
  ;; an ordinary hook error (an extension test raising on purpose) is not one
  (check-equal? (log-problems "my-hook: something went wrong\n") '()))

(test-case "a file that exits 0 with a swallowed no-such-method error fails the sweep as LOG"
  (define dir (make-temporary-directory))
  (define f (build-path dir "stale-send-test.rkt"))
  (with-output-to-file f
    (lambda ()
      (write-string "#lang racket/base\n")
      (write `(require racket/class (file ,(path->string hook))))
      (write-string "\n(add-hook! 'probe (lambda () (send (new object%) insert \"x\")))\n(run-hook 'probe)\n")))
  (define out (open-output-string))
  (define ok?
    (parameterize ([current-output-port out] [current-error-port out])
      (system* (find-executable-path "racket") (path->string sweep)
               "--log" (path->string (build-path dir "logs")) (path->string f))))
  (define text (get-output-string out))
  (check-false ok? text)
  (check-true (string-contains? text "LOG") text)
  (check-true (string-contains? text "insert on object%") text)
  (delete-directory/files dir))
