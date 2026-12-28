#lang racket/base
;; The footnotes of a note (rackmac #963): which mark, `[^label]`, has which number, and what the words of each are. The parser only says where the marks are.
;; Not re-exported by main.rkt: require it by its path.
(require racket/contract/base racket/list racket/string "main.rkt" (only-in "refs.rkt" normalize-label))
(provide
 (contract-out
  ;; label: as it is compared. words: the inlines after `[^label]:`, up to the next one or the paragraph's end. mark: that `[^label]`. cited: where the first mark
  ;; that leads to it is, if there is any.
  [struct footnote ([label string?] [number exact-positive-integer?] [mark footnote-ref?] [words (listof inline?)] [cited (or/c #f exact-nonnegative-integer?)])]
  [document-footnotes (-> document? footnotes?)]
  [footnotes? (-> any/c boolean?)]
  [footnotes-all (-> footnotes? (listof footnote?))]                    ; by their numbers
  ;; The footnote that a mark is of, or #f when it has no words, and is then text like any other.
  [footnote-of (-> footnotes? footnote-ref? (or/c #f footnote?))]
  [raised (-> exact-positive-integer? string?)]                         ; a number as a mark: 12 is ¹²
  ;; Whether the words of a footnote begin at this mark.
  [footnote-start? (-> footnotes? footnote-ref? boolean?)]
  [footnote-ref-at (-> document? exact-nonnegative-integer? (or/c #f footnote-ref?))]
  ;; What a paragraph says before the words of its footnotes, and each of these with its mark.
  [paragraph-parts (-> (listof inline?) (values (listof inline?) (listof (cons/c footnote-ref? (listof inline?)))))]))

(struct footnote (label number mark words cited) #:transparent)
;; by-label: label -> footnote. starts: where the words of any begin, also of a label that has others before it.
(struct footnotes (all by-label starts))

(define (break? i) (or (soft-break? i) (hard-break? i)))
(define (starts-here? is before)     ; is: from a mark on
  (and (footnote-ref? (first is)) (or (not before) (break? before)) (pair? (rest is)) (text? (second is)) (string-prefix? (text-value (second is)) ":")))

(define (paragraph-parts inlines)
  (define-values (parts now)         ; the last first
    (for/fold ([parts '()] [now '()] #:result (values (cons (reverse now) parts) #f)) ([is (in-iterate inlines)] [before (in-list (cons #f inlines))])
      (cond [(starts-here? is before) (values (cons (reverse now) parts) (list (first is)))]
            [else (values parts (cons (first is) now))])))
  (define all (map without-last-break (reverse parts)))
  (values (first all) (for/list ([p (in-list (rest all))]) (cons (first p) (without-colon (rest p))))))
(define (in-iterate l) (let next ([l l]) (if (null? l) '() (cons l (next (rest l))))))
(define (without-last-break is) (if (and (pair? is) (break? (last is))) (drop-right is 1) is))
(define (without-colon is)
  (define t (first is))
  (define blanks (cdar (regexp-match-positions #px"^:\\s*" (text-value t))))
  (if (= blanks (string-length (text-value t)))
      (rest is)
      (cons (text (+ (inline-start t) blanks) (inline-end t) (inline-tokens t) (substring (text-value t) blanks)) (rest is))))

(define nothing (footnotes '() (hash) (hasheqv)))
(define (document-footnotes doc)
  (if (and (extension-set-footnotes (document-extensions doc)) (regexp-match? #rx"\\[\\^[^\n]*\\]:" (document-text doc))) (found doc) nothing))
(define (found doc)
  (define marks '())                 ; the labels in the order of their first marks, the last first
  (define cited (make-hash))         ; label -> where its first mark is
  (define words (make-hash))         ; label -> (cons mark inlines)
  (define labels '())                ; of those, the last first
  (define starts (make-hasheqv))
  (define (inline! i)
    (cond [(footnote-ref? i) (let ([label (label-of i)]) (unless (hash-has-key? cited label) (hash-set! cited label (inline-start i)) (set! marks (cons label marks))))]
          [(strong? i) (for-each inline! (strong-children i))]
          [(emph? i) (for-each inline! (emph-children i))]
          [(strike? i) (for-each inline! (strike-children i))]
          [(link? i) (for-each inline! (link-children i))]
          [else (void)]))
  (define (block! b)
    (cond
      [(paragraph? b)
       (define-values (before notes) (paragraph-parts (block-inlines b)))
       (for-each inline! before)
       (for ([n (in-list notes)])
         (define label (label-of (car n)))
         (hash-set! starts (inline-start (car n)) #t)
         (unless (hash-has-key? words label) (hash-set! words label n) (set! labels (cons label labels))))]
      [(or (heading? b) (table-cell? b)) (for-each inline! (block-inlines b))]
      [(block-quote? b) (for-each block! (block-quote-children b))]
      [(list-block? b) (for-each block! (list-block-children b))]
      [(list-item? b) (for-each block! (list-item-children b))]
      [(table? b) (for-each block! (table-head b)) (for ([r (in-list (table-rows b))]) (for-each block! r))]
      [else (void)]))
  (for-each block! (document-children doc))
  ;; those that no mark leads to come after the others
  (define all
    (for/list ([label (in-list (append (filter (lambda (l) (hash-has-key? words l)) (reverse marks)) (filter (lambda (l) (not (hash-has-key? cited l))) (reverse labels))))] [n (in-naturals 1)])
      (define its (hash-ref words label))
      (footnote label n (car its) (cdr its) (hash-ref cited label #f))))
  (footnotes all (for/hash ([f (in-list all)]) (values (footnote-label f) f)) starts))

(define (raised n) (list->string (for/list ([c (in-string (number->string n))]) (string-ref "⁰¹²³⁴⁵⁶⁷⁸⁹" (- (char->integer c) 48)))))

(define (label-of mark) (normalize-label (footnote-ref-label mark)))
(define (footnote-of its mark) (hash-ref (footnotes-by-label its) (label-of mark) #f))
(define (footnote-start? its mark) (hash-ref (footnotes-starts its) (inline-start mark) #f))

(define (footnote-ref-at doc position)
  (define b (block-at doc position))
  (and b (leaf-block? b)
       (let find ([is (block-inlines b)])
         (for/or ([i (in-list is)] #:when (and (<= (inline-start i) position) (< position (inline-end i))))
           (cond [(footnote-ref? i) i]
                 [(strong? i) (find (strong-children i))]
                 [(emph? i) (find (emph-children i))]
                 [(strike? i) (find (strike-children i))]
                 [(link? i) (find (link-children i))]
                 [else #f])))))
