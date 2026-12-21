#lang racket/base
;; The shared worker place (rackmac/worker.rkt, A3 #616): a job runs in the place and answers what it would inline;
;; a job that raises raises in the caller; the place keeps serving after; a non-message argument is refused.
(require rackunit racket/place racket/runtime-path racket/string
         "../rackmac/worker.rkt"
         (only-in "../rackmac/ext/library/index-facts.rkt" extract-note-facts note-facts-headings note-facts-tags
                  note-facts-title))
(define-runtime-module-path-index facts "../rackmac/ext/library/index-facts.rkt")
(define-runtime-path fixture "../rackmac-markdown/tests/fixtures/notes-150k.md")

(define note "# Plans\n\nSome #work to do.\n\n## Next\n\n- [ ] call [[Ann]] on 2026-12-24\n")

(test-case "a job answers in the worker what it answers inline"
  (define inline (extract-note-facts note (string->path "/tmp/n.md") "n.md" #:heading-keywords '()))
  (define there (call-in-worker facts 'extract-note-facts/job note (string->path "/tmp/n.md") "n.md" '()))
  (check-equal? there inline)
  (check-equal? (note-facts-title there) "Plans")
  (check-equal? (length (note-facts-headings there)) 2))

(test-case "a large note goes through, and the window's thread is free meanwhile"
  (define text (call-with-input-file fixture (lambda (in) (read-string 10000000 in))))
  (define ticks 0)
  (define ticker (thread (lambda () (let loop () (sleep 0.005) (set! ticks (add1 ticks)) (loop)))))
  (define f (call-in-worker facts 'extract-note-facts/job text (string->path "/tmp/big.md") "big.md" '()))
  (kill-thread ticker)
  (check-true (pair? (note-facts-headings f)))
  (unless (worker-inline?)
    (check-true (> ticks 0) "other threads ran while the place worked")))

(test-case "a job that raises raises in the caller, and the worker keeps serving"
  (check-exn #rx"extract-note-facts/job" (lambda () (call-in-worker facts 'extract-note-facts/job 42 "x" "y" '())))
  (check-equal? (note-facts-title (call-in-worker facts 'extract-note-facts/job "# A\n" (string->path "/a.md") "a" '()))
                "A"))

(test-case "arguments that are not place messages are refused before they are sent"
  (unless (worker-inline?)
    (check-exn #rx"not place messages" (lambda () (call-in-worker facts 'extract-note-facts/job (lambda () 1) "x" "y" '())))))

(test-case "jobs from several threads each get their own answer"
  (define results
    (for/list ([i 6])
      (define ch (make-channel))
      (thread (lambda () (channel-put ch (note-facts-title
                                          (call-in-worker facts 'extract-note-facts/job (format "# N~a\n" i)
                                                          (string->path "/n.md") "n" '())))))
      ch))
  (check-equal? (map channel-get results) (for/list ([i 6]) (format "N~a" i))))

(test-case "a stopped worker starts again for the next job"
  (stop-worker!)
  (check-equal? (note-facts-title (call-in-worker facts 'extract-note-facts/job "# Again\n" (string->path "/a.md") "a" '()))
                "Again"))
