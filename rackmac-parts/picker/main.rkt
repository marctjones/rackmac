#lang rackmac/part
;; Rackmac's picker: a field and a list under it that what is typed makes shorter. The arrows move in the list while the field is
;; typed in, Return or a click picks. Below the list stands what the chosen one does. The window closes it.
(require rackmac/elements rackmac/shell racket/list racket/string)
(provide start)

(define (start _grants) (provide-service! 'picker choose))
(define (choose request answer)
  (element-view (pick-request-title request) (lambda () (chooser request answer))))

(define (chooser request answer)
  (define candidates (pick-request-candidates request))
  (define typed (signal (pick-request-initial request)))
  ;; Where what is typed is an answer, Return gives that until a row is chosen.
  (define at-first (if (pick-request-typed? request) #f 0))
  (define chosen (signal at-first))
  (define shown (computed (lambda () (ranked (signal-ref typed) candidates))))
  (define at (signal-map (lambda (i found) (and i (< i (length found)) i)) chosen shown))
  (define help
    (signal-map (lambda (i found) (or (and i (< i (length found)) (candidate-help (list-ref found i))) "")) at shown))
  (define rows
    (list-view #:source (signal-map rows-of shown) #:role 'list-box #:style 'popup-list #:name (pick-request-title request)
               #:grow 1 #:empty "Nothing with these words"
               #:selected at
               #:on-select (lambda (i) (signal-set! chosen i))
               #:on-activate (lambda (i) (answer (list-ref (signal-peek shown) i)))))
  (define field
    (text-field typed #:name (pick-request-prompt request) #:placeholder (pick-request-prompt request) #:suggestions rows
                #:on-edit (lambda (s) (with-transaction (signal-set! typed s) (signal-set! chosen at-first)))
                #:on-enter (lambda (s) (when (pick-request-typed? request) (answer s)))))
  (define problem (pick-request-problem request))
  (column #:grow 1 #:gap 6 #:align 'stretch
          field
          (and problem (text problem #:wrap? #t))
          (if (null? candidates) (text "Type an answer and press Return." #:foreground 'text-2) rows)
          (and (ormap candidate-help candidates) (text help #:wrap? #t #:foreground 'text-2 #:live 'polite))))

(define (rows-of found)
  (list-source (range (length found))
               #:label (lambda (i) (candidate-title (list-ref found i)))
               #:detail (lambda (i) (candidate-detail (list-ref found i)))))

;; Those whose title has every word typed. First where the title starts with what is typed, then where each word starts one of its
;; words; those that go equally well keep their order.
(define (ranked typed candidates)
  (define sought (string-foldcase (string-trim typed)))
  (define words (string-split sought))
  (define (rank c)
    (define title (string-foldcase (candidate-title c)))
    (cond [(not (has-the-words? sought title)) #f]
          [(string-prefix? title sought) 2]
          [(for/and ([w (in-list words)]) (for/or ([t (in-list (string-split title))]) (string-prefix? t w))) 1]
          [else 0]))
  (define found (for*/list ([c (in-list candidates)] [r (in-value (rank c))] #:when r) (cons r c)))
  (map cdr (sort found > #:key car)))
