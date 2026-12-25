#lang racket/base
;; Which candidates of the picker go with what is typed, and in what order (rackmac #841). The way is an entry of the registry, which a part may add,
;; and the setting picker.matcher chooses one:
;;
;;   (register! 'matcher 'exact (matcher "The exact name" (lambda (typed titles) (for/list ([t titles]) (and (string=? t typed) 1)))))
(require racket/contract/base racket/list racket/string (only-in "../rally/rally/main.rkt" has-the-words?)
         "../rackmac-kernel/main.rkt" "entries.rkt" "settings.rkt")
(provide (contract-out [matching (-> string? (listof string?) (listof exact-nonnegative-integer?))]))   ; the places of those that match, the best first

(define-registry-kind matcher #:key symbol? #:value matcher? #:doc "A way to match what is typed in the picker with what can be picked.")

;; One that fails, or answers for another number of titles, has the usual one stand in; the kernel has reported it.
(define (matching typed titles)
  (define chosen (registry-lookup 'matcher (setting-now 'picker.matcher)))
  (define ranks
    (or (and chosen
             (with-handlers ([exn:fail? (lambda (_) #f)])
               (define ranks ((matcher-rank (entry-value chosen)) typed titles))
               (and (= (length ranks) (length titles)) ranks)))
        (by-words typed titles)))
  ;; those that go equally well keep their order
  (map cdr (sort (for/list ([r (in-list ranks)] [i (in-naturals)] #:when r) (cons r i)) > #:key car)))

;; Those that have every word typed. First where the title starts with what is typed, then where each word starts one of its words.
(define (by-words typed titles)
  (define sought (string-foldcase (string-trim typed)))
  (define words (string-split sought))
  (for/list ([t (in-list titles)])
    (define title (string-foldcase t))
    (cond [(not (has-the-words? sought title)) #f]
          [(string-prefix? title sought) 2]
          [(let ([its (string-split title)]) (for/and ([w (in-list words)]) (for/or ([i (in-list its)]) (string-prefix? i w)))) 1]
          [else 0])))

;; Those that have the letters typed in that order, whatever is between them: "sva" finds Save As. A letter that starts a word counts most,
;; then one right after the letter before it.
(define (by-letters typed titles)
  (define sought (string->list (string-foldcase (string-replace typed " " ""))))
  (for/list ([t (in-list titles)]) (letters-score sought (string-foldcase t))))
;; ends: for each place of the title, the best score with the last letter so far there, or #f.
(define (letters-score sought title)
  (define n (string-length title))
  (define (starts-word? i) (or (zero? i) (not (char-alphabetic? (string-ref title (sub1 i))))))
  (for/fold ([ends #f] #:result (if ends (for/fold ([best #f]) ([e (in-vector ends)] #:when e) (if best (max best e) e)) 0)) ([c (in-list sought)])
    (define next (make-vector n #f))
    (for/fold ([before #f]) ([i (in-range n)])     ; the best that ended before the letter to the left of this one
      (define beside (and ends (> i 0) (vector-ref ends (sub1 i))))
      (when (char=? c (string-ref title i))
        (define reached (cond [(not ends) 0]
                              [(and beside before) (max (add1 beside) before)]
                              [beside (add1 beside)]
                              [else before]))
        (when reached (vector-set! next i (+ reached (if (starts-word? i) 2 0)))))
      (if (and beside before) (max beside before) (or beside before)))
    next))

(void
 (register! 'matcher 'words (matcher "Their words" by-words))
 (register! 'matcher 'letters (matcher "Letters in their order" by-letters))
 (register! 'setting 'picker.matcher
            (make-setting-spec 'picker.matcher symbol? 'words #:doc "How what is typed in Find a Command, and wherever one of many is picked, is matched."
                               #:scopes '(everywhere)))
 (register! 'settings-item 'picker.matcher
            (settings-item "Find commands by" "What you type in Find a Command is looked for in their names in this way." "Window" 15
                           (list 'choice-of (lambda ()
                                              (sort (for/list ([e (in-list (registry-entries 'matcher))]) (cons (entry-key e) (matcher-title (entry-value e))))
                                                    string-ci<? #:key cdr))))))
