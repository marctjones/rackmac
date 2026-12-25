#lang racket/base
;; What is computed from a document in the background (derived.rkt, rackmac #941), and what Stop leaves of a document in the window.
(require "isolated.rkt" "support.rkt" rackunit
         "../../rackmac-kernel/main.rkt" (only-in "../../rackmac-kernel/part/text.rkt" document-text rope-length)
         (only-in "../../rally/rally/editor.rkt" decoration-from decoration-set decoration-set->list decoration-to hide-range)
         "../commands.rkt" "../derived.rkt" "../files.rkt" "../workspace.rkt")

(start-shell!)
(define (computed-of view name) (hash-ref (document-record-derived (view-record (current-workspace) view)) name #f))

(test-case "what a part computes from a document follows the text, and goes with the part"
  (define p
    (load-approved!
     (part-folder 'measures '((needs (documents read))) '(require rackmac/shell rackmac/text) '(provide start)
                  '(define (start grants) (register! 'derived 'length (derived (lambda (v) (rope-length (document-text v))) 0))))))
  (define view (open-file! (put! "measured.txt" "abc")))
  (until "the first length" (lambda () (eqv? (computed-of view 'length) 3)))
  (type! view "de")
  (until "the next length" (lambda () (eqv? (computed-of view 'length) 5)))
  (end-part! p)
  (until "the length to go" (lambda () (not (computed-of view 'length))))
  (close-all!))

(test-case "a result that comes late is shown where its text is now, until the next one comes"
  (define-values (started go) (values (make-semaphore) (make-semaphore)))
  ;; hides the last three characters
  (define (last-three v)
    (semaphore-post started)
    (semaphore-wait go)
    (define end (rope-length (document-text v)))
    (decoration-set (list (hide-range (- end 3) end))))
  (define entry (register! 'derived 'last-three (derived last-three 0)))
  (define view (open-file! (put! "slow.txt" "abc")))
  (define (hidden)
    (define d (computed-of view 'last-three))
    (and d (for/list ([h (in-list (decoration-set->list d))]) (cons (decoration-from h) (decoration-to h)))))
  (until "the first to start" (lambda () (semaphore-try-wait? started)))
  (type! view "de")
  (semaphore-post go)
  (until "the first result" hidden)
  (check-equal? (hidden) '((2 . 5)) "past what was typed meanwhile")
  (type! view "f")
  (check-equal? (hidden) '((3 . 6)) "and it moves with what is typed after")
  (for ([_ 3]) (semaphore-post go))
  (unregister! entry)
  (close-all!))

(define-command (type-and-hang) #:title "Hang" #:help "Types, then never ends."
  (edit-document! ctx '((0 0 "half ")) #:label "Half")
  (let loop () (sleep 0.01) (loop)))
(test-case "after Stop the document is as it was, with nothing to save"
  (define view (open-file! (put! "stopped.txt" "whole")))
  (define running (thread (lambda () (run! view 'type-and-hang))))
  (until "it to type" (lambda () (equal? (text-in view) "half whole")))
  (until "it to count as a change" (lambda () (unsaved? view)))
  (stop!)
  (until "it to end" (lambda () (sync/timeout 0 running)))
  (turns)
  (check-equal? (text-in view) "whole")
  (check-false (unsaved? view))
  (close-all!))
