#lang racket/base
;; What parts change in a text right before it is saved (before-saving!, small-forms.rkt), such as blanks at the ends of lines. Each is given the words and gives those to save.
;; What differs is one step that Undo takes back, and the caret and the marks stay where they were in all that is the same.
(require racket/contract/base racket/list racket/string
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/text.rkt" document-text rope->string text-change) "compare-lines.rkt" "registry-changes.rkt" "workspace.rkt")
(provide
 (contract-out
  ;; For the interface thread. The document has to be plain text. One that fails, or takes too long, is reported and changes nothing: the text is saved all the same.
  [change-before-saving! (-> view-id? void?)]
  ;; What makes the first text the second, in order: (list from to words), as small as whole lines and what differs in them allow.
  [edits-between (-> string? string? (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?)))]))

(define-registry-kind before-saving
  #:key symbol? #:value (-> string? string?) #:combine 'all #:role 'commit #:access '(documents change)
  #:doc "Changes a text right before it is saved.")

(define (change-before-saving! view)
  (for ([e (in-list (reverse (resolve-every 'before-saving (chain-at (current-workspace) view))))])
    (define record (view-record (current-workspace) view))
    (define value (document-record-value record))
    (define words (rope->string (document-text value)))
    (define wanted (with-handlers ([exn:fail? (lambda (_reported) words)]) ((entry-value e) words)))
    (unless (string=? words wanted)
      (with-handlers ([exn:fail:kernel? void])      ; such as when what tracks or guards the text refuses it
        (void (call-service 'documents 'commit-one (document-record-ref record) (document-record-version record) (text-change value (edits-between words wanted))
                            (hasheq 'label (string-titlecase (string-replace (symbol->string (entry-key e)) "-" " ")))))))))

(define (edits-between old new)
  (define-values (a b) (values (string-split old "\n" #:trim? #f) (string-split new "\n" #:trim? #f)))
  (define (starts lines) (for/fold ([at 0] [all '()] #:result (list->vector (reverse (cons at all)))) ([l (in-list lines)]) (values (+ at (string-length l) 1) (cons at all))))
  (define-values (from-a from-b) (values (starts a) (starts b)))      ; and one past the last line, which has no line break
  (define-values (n m) (values (length a) (length b)))
  ;; Lines i up to i1 of the old stand in the place of j up to j1 of the new, whole.
  (define (whole i i1 j j1)
    (if (and (= i1 n) (= j1 m))
        ;; up to the end of both: the line break before them goes with them
        (let ([back (if (and (> i 0) (> j 0)) 1 0)])
          (list (- (vector-ref from-a i) back) (string-length old) (substring new (- (vector-ref from-b j) back))))
        (list (vector-ref from-a i) (vector-ref from-a i1) (substring new (vector-ref from-b j) (vector-ref from-b j1)))))
  (define (one-by-one i j count)
    (for*/list ([k (in-range count)] [x (in-value (vector-ref va (+ i k)))] [y (in-value (vector-ref vb (+ j k)))] #:unless (string=? x y))
      (define-values (from x-to y-to) (middle x y))
      (define at (vector-ref from-a (+ i k)))
      (list (+ at from) (+ at x-to) (substring y from y-to))))
  (define va (list->vector a))
  (define vb (list->vector b))
  (let loop ([pairs (lines-beside a b)] [i 0] [j 0] [done '()])
    (cond
      [(null? pairs) (append* (reverse done))]
      [(line-pair-same? (first pairs)) (loop (rest pairs) (add1 i) (add1 j) done)]
      [else
       (define-values (run after) (splitf-at pairs (lambda (p) (not (line-pair-same? p)))))
       (define-values (gone come) (values (count line-pair-left run) (count line-pair-right run)))
       (loop after (+ i gone) (+ j come)
             (cons (if (= gone come) (one-by-one i j gone) (list (whole i (+ i gone) j (+ j come)))) done))])))
