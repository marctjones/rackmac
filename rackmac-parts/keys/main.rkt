#lang rackmac/part
;; Rackmac's keys: a key runs what is bound to it, and keys in a row run what is bound to the row. In the middle of a row, a key that
;; does not go on with it ends the row and does nothing else.
;;
;; The state is the keys of a row that were typed so far, or #f.
(require rackmac/shell racket/list racket/string)
(provide start)

(define (start _grants) (provide-service! 'keys keymap))

(define (keymap state rows)
  (define so-far (if (list? state) state '()))
  (define depth (length so-far))
  (define (goes-on? row)
    (define keys (key-row-keys row))
    (and (> (length keys) depth) (equal? (take keys depth) so-far)))
  (define (last-key? row) (= (length (key-row-keys row)) (add1 depth)))
  (for/fold ([table (if (zero? depth) (hash) (hash 'other (key-step #f #f #f)))]) ([row (in-list rows)] #:when (goes-on? row))
    (define key (list-ref (key-row-keys row) depth))
    (cond [(last-key? row) (hash-set table key (key-step #f (key-row-keys row) #f))]
          ;; Keys that are bound and also begin a longer row run.
          [(let ([step (hash-ref table key #f)]) (and step (key-step-keys step))) table]
          [else (hash-set table key (key-step (append so-far (list key)) #f (hint row (add1 depth))))])))

(define (hint row n) (string-append (string-join (take (key-row-shown row) n) " ") " \u2026"))
