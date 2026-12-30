#lang racket/base
;; Work that takes long, away from the thread that asks for it (elsewhere.rkt), and the copies of unsaved work that are written so.
(require "isolated.rkt" rackunit racket/list "../docx.rkt" "../elsewhere.rkt")

(test-case "what the work gives, on another thread than the one that waits"
  (define here (current-thread))
  (check-equal? (written-elsewhere 'test (lambda () (list 1 (eq? here (current-thread))))) '(1 #f))
  (check-equal? (elsewhere 'test (lambda () 2)) 2))

(test-case "what goes wrong is raised where it was asked for, or told in words"
  (check-exn #rx"^No room[.]$" (lambda () (written-elsewhere 'test (lambda () (raise-user-error "No room.")))))
  (check-exn exn:fail:contract? (lambda () (written-elsewhere 'test (lambda () (car '())))))
  (check-equal? (elsewhere 'test (lambda () (raise-user-error "No room."))) "No room."))

(test-case "work ends with whoever is told to stop waiting for it"
  (define-values (began goes-on) (values (make-semaphore) (make-semaphore)))
  (define waiting (thread (lambda () (with-handlers ([exn:break? void]) (written-elsewhere 'test (lambda () (semaphore-post began) (sync never-evt) (semaphore-post goes-on)))))))
  (semaphore-wait began)
  (break-thread waiting)
  (check-not-false (sync/timeout 10 waiting))
  (check-false (semaphore-try-wait? goes-on)))

;; The file is kept opened from one copy to the next: each has to come out as the first would.
(test-case "copies of a .docx document that are written one after the other each have their own words, and nothing of the one before"
  (define file (bytes->immutable-bytes (text->docx "One\nTwo\nThree")))
  (define read (read-docx file))
  (define (typed new)                      ; at the start
    (define n (string-length new))
    (values (string-append new (car read))
            (for/list ([s (in-list (cdr read))]) (list* (if (zero? (first s)) 0 (+ n (first s))) (+ n (second s)) (cddr s)))))
  (define (copy from new) (define-values (words settings) (typed new)) (write-docx from words settings))
  (define first-one (copy file "A"))
  (check-equal? (car (read-docx (copy file "Longer "))) "Longer One\nTwo\nThree\n")
  (check-equal? (copy file "A") first-one)
  (check-equal? (copy (bytes->immutable-bytes (bytes-copy file)) "A") first-one)      ; the same file, opened anew
  (define-values (words settings) (typed ""))
  (check-equal? (write-docx file words settings) file))

(test-case "nothing is kept of a .docx file that nobody has any more"
  (define (used)
    (define file (bytes->immutable-bytes (text->docx "One\nTwo\nThree")))
    (define read (read-docx file))
    (void (write-docx file (string-append "A" (car read)) '()))
    (make-weak-box file))
  (define its (used))
  (for ([_ (in-range 5)] #:when (weak-box-value its)) (collect-garbage))
  (check-true (not (weak-box-value its))))
