#lang racket/base
;; Looking for a pattern away from the window's thread (rackmac #897). A pattern can take longer than anybody waits, such as (a+)+$ on a line of forty
;; letters a, so it is matched by a task, which can be ended at any moment: by who asked, by Stop, and by itself after a while.
(require racket/contract/base
         (only-in "../rally/rally/main.rkt" call-after call-soon)
         (only-in "../rally/rally/editor.rkt" rope? search-replacements text-search?)
         "../rackmac-kernel/main.rkt")
(provide
 (contract-out
  ;; Every place that the search finds, as (list from to words), with what `with` puts there. done: is given them on the window's thread, or 'stopped, or
  ;; 'late when it took too long. Gives what ends the search without a word. For the window's thread, as is the next.
  [find-apart! (-> text-search? rope? string? (-> (or/c list? 'stopped 'late) any) (-> any))]
  [stop-finding! (-> void?)]))

(define longest 10000)     ; ms. A text of 10 MB takes a pattern that is not badly made less than one second

(define ways-to-stop (hasheq))     ; a task that looks -> what ends it, with a word to who asked
(define (stop-finding!) (for ([stop (in-list (hash-values ways-to-stop))]) (stop)))

(define (find-apart! search text with done)
  (define (look)
    (define found
      (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: a pattern was not looked for: ~a" (exn-message e)) '())])
        (search-replacements search text with)))
    (call-soon (lambda () (end! found))))
  (define task (spawn-task #:name 'find-pattern (lambda (_w) (look))))
  (define (forget!)
    (set! ways-to-stop (hash-remove ways-to-stop task))
    (stop-clock!)
    (task-cancel! task))
  (define (end! answer)
    (when (hash-has-key? ways-to-stop task)
      (forget!)
      (done answer)))
  (define stop-clock! (call-after longest (lambda () (end! 'late))))
  (set! ways-to-stop (hash-set ways-to-stop task (lambda () (end! 'stopped))))
  forget!)
