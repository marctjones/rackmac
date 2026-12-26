#lang racket/base
;; New names for several files at once (rackmac #1017): what can be done to all of them, and what is wrong with the names that come of it. Of
;; names alone: nothing here looks at a disk.
(require racket/contract/base racket/list racket/string "file-names.rkt")
(define names/c (listof string?))
(provide
 (contract-out
  ;; Each gives the names in the same order. A file's ending, such as .pdf, is never changed.
  [replace-words (-> names/c string? string? names/c)]                  ; with the same capitals
  [add-before (-> names/c string? names/c)]
  [add-after (-> names/c string? names/c)]                              ; before the ending
  [number-them (-> names/c exact-nonnegative-integer? names/c)]         ; from this number, with as many digits as the last one has
  ;; days: of each, such as "2026-12-25", for a name that has no day in it.
  [put-day-first (-> names/c names/c names/c)]
  ;; What keeps each from its new name, in words for the person, or #f. folders: something that says which folder each is in. there: what a folder has
  ;; now, as names.
  [problems-with (-> (listof any/c) names/c names/c (-> any/c names/c) (listof (or/c #f string?)))]
  ;; The same name to a disk that makes no difference between capitals, or between ways to write an accent.
  [name-key (-> string? string?)]
  ;; One after another, so that none takes a name that another still has. Of files that change names in a ring one goes by a third name, which aside
  ;; gives. pairs: (list old new), of anything that key tells apart.
  [in-turn (-> (listof (list/c any/c any/c)) (-> any/c any/c) (-> any/c any/c) (listof (list/c any/c any/c)))]))

(define (parts-of name)
  (define m (regexp-match #px"^(.+?)([.][[:alnum:]]{1,10})?$" name))
  (if m (values (second m) (or (third m) "")) (values name "")))
(define (ending-of name) (let-values ([(_stem ending) (parts-of name)]) ending))
(define (on-stems names proc)
  (for/list ([name (in-list names)] [i (in-naturals)])
    (define-values (stem ending) (parts-of name))
    (string-append (proc stem i) ending)))

(define (replace-words names from to) (if (string=? from "") names (on-stems names (lambda (stem _i) (string-replace stem from to)))))
(define (add-before names words) (on-stems names (lambda (stem _i) (string-append words stem))))
(define (add-after names words) (on-stems names (lambda (stem _i) (string-append stem words))))
(define (number-them names from)
  (define digits (string-length (number->string (+ from (max 0 (sub1 (length names)))))))
  (on-stems names (lambda (stem i)
                    (define n (number->string (+ from i)))
                    (string-append (make-string (- digits (string-length n)) #\0) n " " stem))))

;; A day that is in the name already goes to the front.
(define day #px"(?<![0-9])((?:19|20)[0-9]{2})-?(0[1-9]|1[0-2])-?(0[1-9]|[12][0-9]|3[01])(?![0-9])")
(define (put-day-first names days)
  (on-stems names
            (lambda (stem i)
              (define m (regexp-match day stem))
              (define rest-of-it (if m (string-trim (string-normalize-spaces (string-replace stem (first m) " " #:all? #f)) #px"[ _-]+") stem))
              (define its-day (if m (string-join (rest m) "-") (list-ref days i)))
              (if (string=? rest-of-it "") its-day (string-append its-day " " rest-of-it)))))

(define (name-key name) (string-foldcase (string-normalize-nfc name)))
(define (problems-with folders olds news there)
  (define places (map cons folders (map name-key news)))
  (define twice (for/fold ([seen (hash)]) ([p (in-list places)]) (hash-update seen p add1 0)))
  (define leaving (for/hash ([f (in-list folders)] [old (in-list olds)]) (values (cons f (name-key old)) #t)))
  (define taken
    (for*/hash ([f (in-list (remove-duplicates folders))] [name (in-list (there f))] [at (in-value (cons f (name-key name)))] #:unless (hash-ref leaving at #f)) (values at #t)))
  (for/list ([old (in-list olds)] [new (in-list news)] [at (in-list places)])
    (cond [(> (hash-ref twice at) 1) "Two files would have this name."]
          [(string=? old new) #f]
          [(problem-with-name new)]
          [(hash-ref taken at #f) "There is already a file with this name."]
          [(and (not (string=? (ending-of old) "")) (string=? (ending-of new) "")) (format "The ending ~a is missing." (ending-of old))]
          [else #f])))

(define (in-turn pairs key aside)
  (let loop ([left pairs] [last-of-all '()] [done '()])
    (define held (for/hash ([p (in-list left)]) (values (key (first p)) p)))
    (define-values (free blocked) (partition (lambda (p) (eq? p (hash-ref held (key (second p)) p))) left))
    (cond [(null? left) (append (reverse done) last-of-all)]
          [(pair? free) (loop blocked last-of-all (append (reverse free) done))]
          [else
           (define-values (old new) (apply values (first left)))
           (define between (aside old))
           (loop (rest left) (cons (list between new) last-of-all) (cons (list old between) done))])))
