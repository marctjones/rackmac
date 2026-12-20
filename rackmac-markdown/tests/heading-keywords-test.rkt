#lang racket/base
;; The heading keyword list's configured value (ast.rkt): `set-heading-keywords!` writes a box every
;; thread reads, so a thread that already exists (the engine's colorers, a worker) parses with the
;; new list; `parameterize` still overrides it for one extent; without a setter the defaults hold.
(require rackunit "../main.rkt")

(define (keyword-of text)
  (heading-keyword (car (document-blocks (parse-document text #:extensions all-extensions)))))

(define (in-thread thunk)
  (define ch (make-channel))
  (thread (lambda () (channel-put ch (thunk))))
  ch)

(test-case "the defaults hold when nobody sets the list"
  (check-equal? (heading-keywords) default-heading-keywords)
  (check-equal? (keyword-of "# TODO Plan\n") "TODO")
  (check-false (keyword-of "# NEXT Plan\n")))

(test-case "a list set in one thread is seen by a thread that already exists"
  (define go (make-semaphore 0))
  (define ch (make-channel))
  ;; the reader starts first, so it cannot have inherited the new value at creation
  (thread (lambda () (semaphore-wait go) (channel-put ch (keyword-of "# NEXT Plan\n"))))
  (dynamic-wind
   void
   (lambda ()
     (set-heading-keywords! '("NEXT" "FINISHED"))
     (semaphore-post go)
     (check-equal? (channel-get ch) "NEXT")
     (check-equal? (channel-get (in-thread (lambda () (heading-keywords)))) '("NEXT" "FINISHED")))
   (lambda () (set-heading-keywords! default-heading-keywords)))
  (check-equal? (keyword-of "# TODO Plan\n") "TODO"))

(test-case "parameterize overrides the configured list for its extent only"
  (parameterize ([heading-keywords '("LATER")])
    (check-equal? (keyword-of "# LATER Plan\n") "LATER")
    (check-false (keyword-of "# TODO Plan\n")))
  (check-equal? (keyword-of "# TODO Plan\n") "TODO"))

(test-case "the setter checks its argument"
  (check-exn exn:fail:contract? (lambda () (set-heading-keywords! "TODO DONE")))
  (check-exn exn:fail:contract? (lambda () (set-heading-keywords! '(TODO))))
  (check-equal? (heading-keywords) default-heading-keywords))
