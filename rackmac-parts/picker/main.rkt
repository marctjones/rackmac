#lang rackmac/part
;; Rackmac's picker: a field and a list under it that what is typed makes shorter. The arrows move in the list while the field is
;; typed in, Return or a click picks. Below the list stands what the chosen one does. The window closes it.
(require rackmac/elements rackmac/shell racket/list)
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
  (define shown (signal-map (picking-find request) typed))
  (define at (signal-map (lambda (i found) (and i (< i (length found)) i)) chosen shown))
  (define highlighted (signal-map (lambda (i found) (and i (< i (length found)) (list-ref found i))) at shown))
  (define help (signal-map (lambda (c) (or (and c (candidate-help c)) "")) highlighted))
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
  ;; the window offers what else can be done with the one chosen
  (define tell! (picking-at! request))
  (while-attached! rows (lambda () (tell! (signal-peek highlighted)) (signal-observe! highlighted tell!)))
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
