#lang racket/base
;; The part of CSS that drawing programs write in an SVG file: rules with names, classes, ids and what they are inside of. Conditions (@media and the
;; rest) and selectors of any other kind are passed over. Pure.
(require racket/contract/base racket/list racket/match racket/string)
(define says/c (listof (cons/c symbol? string?)))
(define looks/c (vector/c string? (or/c #f string?) (listof string?) hash? #:flat? #t))
(provide
 (contract-out
  [struct rule ([selector (listof any/c)] [weight exact-nonnegative-integer?] [says says/c] [must says/c] [at exact-nonnegative-integer?])]
  ;; By what the element itself must have: an id "#x", a class ".x", a name, or "*".
  [read-rules (-> string? (hash/c string? (listof rule?) #:immutable #t #:flat? #t))]
  [read-declarations (-> string? (values says/c says/c))]                     ; the second: those that are !important
  ;; An element for these: (vector name id classes attributes), id #f for none, and the attributes a hash. within: what it is in, the nearest first.
  [rules-for (-> hash? looks/c (listof looks/c) (listof rule?))]))            ; the weakest first

;; at: which rule of the file it is. selector: from the right, each (cons how part): how is 'here, 'inside or 'child, and part (vector name-or-#f id-or-#f classes tests).
;; A test: (list attribute how words), how as in [a^=b], or "" when it need only be there. must: what is !important.
(struct rule (selector weight says must at))
(define most-rules 5000)
(define most-alike 300)       ; rules for one id, class or name
(define most-looks 1000)      ; at an element or one round it, for one rule
(define most-characters 2000000)

(define (read-declarations s)
  (define plain (if (regexp-match? #rx"/[*]" s) (regexp-replace* #px"/[*].*?[*]/" s " ") s))
  (for*/fold ([says '()] [must '()] #:result (values (reverse says) (reverse must)))
             ([one (in-list (string-split plain #px";(?![^(]*\\))"))]
              [m (in-value (regexp-match #px"^\\s*([-a-zA-Z]+)\\s*:\\s*(.*?)\\s*(!\\s*important\\s*)?$" one))] #:when m)
    (define its (cons (string->symbol (string-downcase (second m))) (string->immutable-string (third m))))
    (if (fourth m) (values says (cons its must)) (values (cons its says) must))))

(define (read-rules s)
  (for/fold ([found (hash)]) ([r (in-list (rules-in s))] #:when (< (length (hash-ref found (key-of r) '())) most-alike)) (hash-update found (key-of r) (lambda (rs) (cons r rs)) '())))
(define (key-of r)
  (match-define (vector name id classes _) (cdar (rule-selector r)))
  (cond [id (string-append "#" id)] [(pair? classes) (string-append "." (car classes))] [else (or name "*")]))
(define (rules-in s)
  (define plain (regexp-replace* #rx"<!--|-->" (regexp-replace* #px"/[*].*?[*]/" (substring s 0 (min most-characters (string-length s))) " ") " "))
  (define n (string-length plain))
  (define (find-char c from) (for/first ([i (in-range from n)] #:when (eqv? c (string-ref plain i))) i))
  (define (block-end open)
    (let loop ([i open] [depth 0])
      (cond [(>= i n) n]
            [else (case (string-ref plain i) [(#\{) (loop (add1 i) (add1 depth))] [(#\}) (if (= depth 1) i (loop (add1 i) (sub1 depth)))] [else (loop (add1 i) depth)])])))
  (let loop ([at 0] [out '()] [count 0])
    (define open (find-char #\{ at))
    (cond
      [(or (not open) (> count most-rules)) (reverse out)]
      [else
       (define close (block-end open))
       ;; an @import or @charset before it ends with a semicolon
       (define head (string-trim (last (string-split (string-append " " (substring plain at open)) ";" #:trim? #f))))
       (define next (min n (add1 close)))
       (cond
         [(string-prefix? head "@") (loop next out count)]
         [else
          (define-values (says must) (read-declarations (substring plain (add1 open) close)))
          (define its (for*/list ([one (in-list (string-split head ","))] [sel (in-value (read-selector one))] #:when sel) (rule sel (weight-of sel) says must count)))
          (loop next (append (reverse its) out) (+ count 1 (length its)))])])))

(define test-rx "\\[\\s*([-a-zA-Z:_]+)\\s*(?:([~|^$*]?=)\\s*[\"']?([^\"'\\]]*)[\"']?\\s*)?\\]")
(define part-rx (pregexp (string-append "^([a-zA-Z][-a-zA-Z0-9]*|[*])?((?:[.#][-_a-zA-Z0-9\u0080-\U10FFFF]+|\\[[^\\]]*\\])*)$")))
(define (read-selector s)
  (define words (regexp-match* #px">|(?:\\[[^\\]]*\\]|[^\\s\\[>]|\\[)+" s))
  (define parts
    (for/fold ([out '()] [how 'inside] #:result out) ([w (in-list words)])
      (cond [(string=? w ">") (values out 'child)]
            [else (values (cons (cons how (read-part w)) out) 'inside)])))
  (and (pair? parts) (<= (length parts) 12) (andmap cdr parts)
       ;; how each is found from the one before it here, which is the one after it in the file
       (for/list ([p (in-list parts)] [how (in-list (cons 'here (map car parts)))]) (cons how (cdr p)))))
(define (read-part w)
  (match (regexp-match part-rx w)
    [(list _ name marks)
     (define tests (for/list ([m (in-list (regexp-match* (pregexp test-rx) marks #:match-select cdr))]) (list (string->symbol (first m)) (or (second m) "") (or (third m) ""))))
     (define all (regexp-match* #px"[.#][^.#]+" (regexp-replace* #px"\\[[^\\]]*\\]" marks "")))
     (define (marked c) (for/list ([m (in-list all)] #:when (eqv? c (string-ref m 0))) (substring m 1)))
     (and (or name (pair? all) (pair? tests))
          (vector (and name (not (string=? name "*")) name) (let ([ids (marked #\#)]) (and (pair? ids) (car ids))) (marked #\.) tests))]
    [_ #f]))
(define (weight-of sel)
  (for/sum ([p (in-list sel)])
    (match-define (vector name id classes tests) (cdr p))
    (+ (if id 10000 0) (* 100 (+ (length classes) (length tests))) (if name 1 0))))

(define (fits? part e)
  (match-define (vector name id classes tests) part)
  (match-define (vector its-name its-id its-classes attrs) e)
  (and (or (not name) (string=? name its-name)) (or (not id) (equal? id its-id)) (andmap (lambda (c) (member c its-classes)) classes)
       (andmap (lambda (t) (passes? t (hash-ref attrs (first t) #f))) tests) #t))
(define (passes? t v)
  (match-define (list _ how words) t)
  (and v
       (case how
         [("") #t] [("=") (string=? v words)] [("~=") (member words (string-split v))] [("|=") (or (string=? v words) (string-prefix? v (string-append words "-")))]
         [("^=") (string-prefix? v words)] [("$=") (string-suffix? v words)] [("*=") (string-contains? v words)] [else #f])))
(define (matches? sel e within)
  (define left most-looks)
  (let up ([sel sel] [chain (cons e within)])
    (match sel
      ['() #t]
      [(cons (cons how part) more)
       (define (here chain) (set! left (sub1 left)) (and (> left 0) (pair? chain) (fits? part (car chain)) (up more (cdr chain))))
       (if (eq? how 'inside)
           (let any ([chain chain]) (and (pair? chain) (or (here chain) (any (cdr chain)))))
           (here chain))])))
(define (rules-for rules e within)
  (match-define (vector name id classes _) e)
  (define keys (list* "*" name (append (if id (list (string-append "#" id)) '()) (map (lambda (c) (string-append "." c)) (remove-duplicates classes)))))
  (define its (for*/list ([k (in-list keys)] [r (in-list (hash-ref rules k '()))] #:when (matches? (rule-selector r) e within)) r))
  (sort its (lambda (a b) (or (< (rule-weight a) (rule-weight b)) (and (= (rule-weight a) (rule-weight b)) (< (rule-at a) (rule-at b)))))))
