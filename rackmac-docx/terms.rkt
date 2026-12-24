#lang racket/base
;; The defined terms of a contract or a policy, found in its words alone: what stands in quotation marks and is said to mean something, as in "Fee" means ...,
;; or is given as a name in brackets, as in (the "Buyer"). In English only.
(require racket/contract/base racket/list racket/string)
(provide (contract-out
          ;; definitions: the place of each, in order, (from . to) without the quotation marks. uses: the places where it is used otherwise.
          [struct defined-term ([words string?] [definitions (non-empty-listof place/c)] [uses (listof place/c)])]
          ;; In the order in which they are defined. Every paragraph ends with a newline.
          [defined-terms (-> string? (listof defined-term?))]))
(define place/c (cons/c exact-nonnegative-integer? exact-nonnegative-integer?))
(struct defined-term (words definitions uses) #:transparent)

(define quoted #px"[\u201C\"]((?:\\p{Lu}|\\p{N})[^\u201C\u201D\"\n]{0,59})[\u201D\"]")
;; right after the closing mark, also after others that are defined with it
(define others "(?:\\s*(?:,|and|or|,\\s*(?:and|or))\\s*(?:the\\s+)?[\u201C\"][^\u201C\u201D\"\n]{1,60}[\u201D\"])*")
(define says-meaning
  (pregexp (string-append "^" others "\\s*(?::|(?:,[^.\n]{0,80},\\s*)?(?:(?:shall|will)\\s+)?(?:means?|refers?\\s+to|(?:has|have)\\s+the\\s+(?:respective\\s+)?meanings?|(?:is|are)\\s+defined)\\b)")))
(define longest-bracket 120)

(define (definition? s from to)            ; the place with its quotation marks
  (define line-from (let loop ([i from]) (if (or (zero? i) (char=? (string-ref s (sub1 i)) #\newline)) i (loop (sub1 i)))))
  (define line-to (let loop ([i to]) (if (or (= i (string-length s)) (char=? (string-ref s i) #\newline)) i (loop (add1 i)))))
  (define before (regexp-match-positions #rx"[(][^()]*$" s line-from from))
  (define after (regexp-match-positions #rx"^[^()]*[)]" s to line-to))
  (or (regexp-match? says-meaning s to line-to)
      (and before after (<= (- (cdar after) (caar before)) longest-bracket))))

(define (defined-terms text)
  (define s (string-replace text "\u00A0" " "))      ; \\s is no no-break space; the places stay
  (define found                              ; (cons words place), in order
    (for*/list ([m (in-list (regexp-match-positions* quoted s #:match-select values))]
                #:when (definition? s (car (first m)) (cdr (first m)))
                [words (in-value (string-trim (substring s (car (second m)) (cdr (second m))) #px"[\\s,.;:]+" #:left? #f))]
                #:unless (string=? words ""))
      (cons words (cons (car (second m)) (+ (car (second m)) (string-length words))))))
  (define names (remove-duplicates (map car found)))
  (define definitions (map cdr found))
  (define uses (if (null? names) (hash) (uses-of s names definitions)))
  (for/list ([name (in-list names)])
    (defined-term name (for/list ([f (in-list found)] #:when (equal? (car f) name)) (cdr f)) (reverse (hash-ref uses name '())))))

;; A longer term is found before one that is in it, so that Confidential Information is no use of Information. Of each its plural counts too.
(define (uses-of s names definitions)
  (define of (for*/fold ([h (hash)]) ([name (in-list (reverse names))] [form (in-list (cons name (plurals name)))]) (hash-set h (string-normalize-spaces form) name)))
  (define all (sort (hash-keys of) > #:key string-length))
  (define any
    (pregexp (string-append "(?<!\\p{L}|\\p{N})(?:"
                            (string-join (for/list ([form (in-list all)]) (string-replace (regexp-quote form) " " "\\s+")) "|")
                            ")(?!\\p{L}|\\p{N})")))
  (define defined (for/hasheqv ([d (in-list definitions)]) (values (car d) #t)))
  (for/fold ([uses (hash)]) ([m (in-list (regexp-match-positions* any s))] #:unless (hash-ref defined (car m) #f))
    (hash-update uses (hash-ref of (string-normalize-spaces (substring s (car m) (cdr m)))) (lambda (l) (cons m l)) '())))
(define (plurals name)
  (cond [(regexp-match? #px"[^aeiouAEIOU]y$" name) (list (string-append (substring name 0 (sub1 (string-length name))) "ies"))]
        [(regexp-match? #px"(?:s|x|z|ch|sh)$" name) (list (string-append name "es"))]
        [else (list (string-append name "s"))]))
