#lang rackmac/part
;; Links in a note as a person makes them: Insert Link, Remove Link, and the names of notes and headings that are offered after [[.
(require racket/list racket/string rackmac/documents rackmac/editor rackmac/markdown rackmac/notes rackmac/shell rackmac/text "editing.rkt" "marks.rkt")
(provide add-links!)

;; ---- the names that are offered ------------------------------------------------------------------------

(define (headings-to-name titles) (filter (lambda (s) (and (nameable? s) (not (string=? s "")))) titles))

;; Those with what was typed, first those that start with it.
(define (matching typed all)
  (define wanted (string-foldcase (string-trim typed #:right? #f)))
  (define-values (first-ones others)
    (partition (lambda (s) (string-prefix? (string-foldcase s) wanted)) (filter (lambda (s) (string-contains? (string-foldcase s) wanted)) all)))
  (define found (append (sort first-ones string-ci<?) (sort others string-ci<?)))
  (take found (min 50 (length found))))

;; [[No offers the notes, [[Prices#Te the headings of that note, and [[#Te those of this one.
(define (names-after view before text _position)
  (define m (regexp-match-positions #px"\\[\\[([^][|#\n]*)(?:(#)([^][|#\n]*))?$" before))
  (define (part n) (let ([p (list-ref m n)]) (and p (substring before (car p) (cdr p)))))
  (define (offered start all) (cons (car (list-ref m start)) (for/list ([s (in-list (matching (part start) all))]) (cons s (string-append s "]]")))))
  (cond
    [(not m) #f]
    [(not (part 2)) (offered 1 (filter nameable? (note-names view)))]
    [else (define name (string-trim (part 1)))
          (offered 3 (headings-to-name (if (string=? name "") (heading-titles (parsed-text text)) (note-headings view name))))]))

;; ---- the link at the caret ----------------------------------------------------------------------------

(define (link-here ctx)
  (define-values (from to) (selected ctx))
  (define doc (tree-in ctx))
  (define l (or (link-at doc from) (and (= from to) (> from 0) (link-at doc (sub1 from)))))
  (and l (<= to (md:inline-end l)) l))
(define (token-of l role) (findf (lambda (t) (eq? (md:token-role t) role)) (md:inline-tokens l)))
;; The words that show for it, with their marks. #f: they are the address itself.
(define (words-of ctx l)
  (define-values (open close) (values (token-of l 'link-open) (token-of l 'link-close)))
  (cond [(and (md:link? l) open close) (words-between ctx (md:token-end open) (md:token-start close))]
        [(md:link? l) #f]
        [else (md:wiki-link-alias l)]))
(define (target-here ctx)
  (define l (link-here ctx))
  (cond [(not l) #f]
        [(md:link? l) (md:link-dest l)]
        [else (string-append (md:wiki-link-target l) (if (md:wiki-link-heading l) (string-append "#" (md:wiki-link-heading l)) ""))]))

;; What was typed, as (list kind target words): a heading of this note, a note beside it, a file there, or an address. words: what shows when none are chosen.
(define (meant typed ctx)
  (define s (string-trim typed))
  (define view (context-view ctx))
  (define (same? a) (string-ci=? a s))
  (define note+heading (regexp-match #px"^([^#]+)#(.+)$" s))
  (define notes (filter nameable? (note-names view #:beside? #t)))
  (define (note-of name) (findf (lambda (n) (or (string-ci=? n name) (string-ci=? (string-append n ".md") name))) notes))
  (cond
    [(string=? s "") (error "A link needs an address.")]
    [(findf (lambda (h) (or (same? h) (string-ci=? (string-append "#" h) s) (string=? (string-append "#" (slug h)) s))) (headings-to-name (heading-titles (tree-in ctx))))
     => (lambda (h) (list 'heading (string-append "#" (slug h)) h))]
    [(note-of s) => (lambda (n) (list 'note n n))]
    [(and note+heading (note-of (second note+heading))) => (lambda (n) (list 'note (string-append n "#" (third note+heading)) n))]
    [(and (nameable? s) (file-target view s)) => (lambda (target) (list 'file target s))]
    [(regexp-match? #px"\\s" s) (error (format "There is no note or heading named \u201C~a\u201D here." s))]
    [else
     (define address (typed-address s))
     (define refusal (link-refusal view address))
     (when refusal (error refusal))
     (list 'web (in-parentheses address) s)]))

(define (link-text kind target words shown)
  (cond [(and (eq? kind 'note) (not words)) (format "[[~a]]" target)]
        [(eq? kind 'note)
         (define at (regexp-match #rx"^([^#]*)(?:#(.*))?$" target))
         (format "[~a](~a.md~a)" words (as-target (second at)) (if (third at) (string-append "#" (slug (third at))) ""))]
        [else (format "[~a](~a)" (or words (escaped shown)) target)]))

;; On the chosen words, or the word that the caret is in, or on the words of the link that is there.
(define (put-link! ctx typed)
  (define l (link-here ctx))
  (define-values (from to)
    (let-values ([(from to) (selected ctx)])
      (cond [l (values (md:inline-start l) (md:inline-end l))]
            [(< from to) (without-blanks ctx from to)]
            [else (word-around ctx from)])))
  (define words (if l (words-of ctx l) (and (< from to) (words-between ctx from to))))
  (when (and words (regexp-match? #rx"\n[ \t\r]*\n" words)) (error "A link cannot go over more than one paragraph."))
  (define-values (kind target shown) (apply values (meant typed ctx)))
  (define its-target (and l (md:link? l) (token-of l 'link-dest)))
  (cond
    [(and its-target (not (eq? kind 'note)))         ; its title stays
     (change! ctx (list (list (md:token-start its-target) (md:token-end its-target) target)) #:label "Link")]
    [else
     (define new (link-text kind target words shown))
     (change! ctx (list (list from to new)) #:label "Link")
     (select! ctx (+ from (string-length new)))]))

(define (without-blanks ctx from to)
  (define words (words-between ctx from to))
  (define start (+ from (- (string-length words) (string-length (string-trim words #:right? #f)))))
  (values start (max start (- to (- (string-length words) (string-length (string-trim words #:left? #f)))))))
(define (word-around ctx at)
  (define before (words-between ctx (max 0 (- at 200)) at))
  (define after (words-between ctx at (min (rope-length (text-in ctx)) (+ at 200))))
  (define left (string-length (first (regexp-match #px"(?:\\p{L}|\\p{N})*$" before))))
  (define right (string-length (first (regexp-match #px"^(?:\\p{L}|\\p{N})*" after))))
  (if (and (positive? left) (positive? right)) (values (- at left) (+ at right)) (values at at)))

(define (remove-link! ctx)
  (define l (link-here ctx))
  (unless (and l (or (not (md:link? l)) (token-of l 'link-close))) (error "There is no link here."))
  (define from (md:inline-start l))
  (define words (or (words-of ctx l) (inlines->text (list l))))
  (change! ctx (list (list from (md:inline-end l) words)) #:label "Remove Link")
  (select! ctx (+ from (string-length words))))

;; An address that stands alone is a link because it is one, so there is nothing to take off. The menu bar asks this at every key, so nothing is parsed for it: the look says it.
(define (link-in-brackets-here? ctx)
  (define-values (from _to) (selected ctx))
  (define look (context-derived ctx 'markdown-look))
  (and (decoration-set? look)
       (for/or ([d (in-list (decorations-in look (max 0 (sub1 from)) (add1 from)))])
         (define spec (decoration-spec d))
         (define-values (start end) (values (decoration-from d) (decoration-to d)))
         (and (<= start from end) (< start end) (eq? (decoration-kind d) 'mark) (styled? spec) (eq? (styled-style spec) 'link)
              (string=? (words-between ctx start (add1 start)) "[")))))

;; ---- the commands -------------------------------------------------------------------------------------

(define (add-links!)
  (register! 'text-completions 'markdown names-after #:scope here)
  (register! 'command 'insert-link
             (make-command 'insert-link put-link! #:title "Lin&k\u2026" #:applies in-writable-note?
                           #:help "Makes the selected words a link to a web page, a note beside this one or a heading, or changes the link here."
                           #:arguments (list (make-argument 'target string-type #:prompt "Web address, or the name of a note or heading" #:default target-here)))
             #:scope here)
  (register! 'command 'remove-link
             (make-command 'remove-link remove-link! #:title "Remo&ve Link" #:help "Makes the link here ordinary words again."
                           #:applies (lambda (ctx) (and (in-writable-note? ctx) (link-in-brackets-here? ctx))))
             #:scope here)
  (register! 'menu-item 'insert-link (menu-item 'insert-link 'format 50 10) #:scope here)
  (register! 'menu-item 'remove-link (menu-item 'remove-link 'format 50 15) #:scope here)
  (register! 'key-binding (key-chord "Mod+K") (invocation-template 'insert-link '()) #:scope here))
