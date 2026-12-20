#lang racket/base
;; Formatting part of a paragraph (rackmac/docling/format.rkt, docs/DOCLING-MODE-DESIGN.md §3 rule
;; 2), headless: formatting applies to whole words, the paragraph's text is exactly what it was,
;; runs split at the spaces around the words and merge back when formatted alike, and what comes
;; out is what Save writes (docling/sync.rkt) and reads back.
(require rackunit racket/list racket/string
         "../rackmac/ext/docling/model/format.rkt" "../rackmac/ext/docling/model/json.rkt" "../rackmac/ext/docling/model/model.rkt"
         "../rackmac/ext/docling/model/sync.rkt" "docling-gen.rkt")

(define (r t #:b [b #f] #:i [i #f] #:ref [ref #f] #:link [link #f])
  (run t b i #f #f 'baseline link ref))
(define (texts rs) (map run-text rs))

(test-case "the selection widens to the words it touches; a caret takes its word"
  (check-equal? (word-range "Hello big world" 7 8) '(6 . 9))
  (check-equal? (word-range "Hello big world" 6 9) '(6 . 9))
  (check-equal? (word-range "Hello big world" 3 12) '(0 . 15))
  (check-equal? (word-range "Hello big world" 8 8) '(6 . 9))
  (check-equal? (word-range "Hello big world" 9 9) '(6 . 9) "at the end of a word, that word")
  (check-false (word-range "Hello  world" 6 6) "between two spaces, no word")
  (check-false (word-range "Hello   world" 6 7) "only spaces")
  (check-false (word-range "" 0 0)))

(test-case "a word of a plain run becomes a run of its own; the spaces around it become joins"
  (define out (toggle-format (list (r "Hello big world" #:ref "t1")) 7 8 'bold))
  (check-equal? (texts out) '("Hello" "big" "world"))
  (check-equal? (map run-bold out) '(#f #t #f))
  (check-equal? (map run-ref out) '("t1" #f #f) "the first piece keeps the item")
  (check-equal? (paragraph-text out) "Hello big world"))

(test-case "toggling twice gives one run again, with its item"
  (define once (toggle-format (list (r "Hello big world" #:ref "t1")) 6 9 'bold))
  (check-equal? (toggle-format once 6 9 'bold) (list (r "Hello big world" #:ref "t1")))
  (check-equal? (toggle-format (toggle-format (list (r "Hello big world" #:ref "t1")) 0 15 'italic) 0 15 'italic)
                (list (r "Hello big world" #:ref "t1"))))

(test-case "a toggle turns on unless every selected word has it; across run boundaries"
  (define rs (list (r "one" #:ref "a") (r "two" #:b #t #:ref "b") (r "three" #:ref "c")))
  (define all (toggle-format rs 0 13 'bold))
  (check-equal? (texts all) '("one two three") "all bold: one run")
  (check-true (run-bold (car all)))
  (check-equal? (run-ref (car all)) "a")
  (define off (toggle-format all 0 13 'bold))
  (check-equal? (map run-bold off) '(#f) "all had it: off")
  (define partly (toggle-format rs 4 13 'bold))                ; two and three: "two" already bold, "three" not
  (check-equal? (texts partly) '("one" "two three"))
  (check-equal? (map run-bold partly) '(#f #t)))

(test-case "formatting part of a bold run splits it, keeping the look of the rest"
  (define out (toggle-format (list (r "aa bb cc" #:b #t #:ref "x")) 3 5 'bold))
  (check-equal? (texts out) '("aa" "bb" "cc"))
  (check-equal? (map run-bold out) '(#t #f #t))
  (check-equal? (map run-ref out) '("x" #f #f)))

(test-case "superscript, subscript, underline, strike and links work like bold"
  (for ([kind '(underline strike super sub italic)])
    (define out (toggle-format (list (r "a b c")) 2 3 kind))
    (check-equal? (texts out) '("a" "b" "c") (symbol->string kind))
    (check-true (run-flag? (cadr out) kind))
    (check-equal? (toggle-format out 2 3 kind) (list (r "a b c")) (symbol->string kind)))
  (define linked (set-link (list (r "see the docs now")) 4 12 "https://example.com/d"))
  (check-equal? (texts linked) '("see" "the docs" "now"))
  (check-equal? (map run-link linked) '(#f "https://example.com/d" #f))
  (check-equal? (map run-link (set-link linked 4 12 #f)) '(#f) "no link again: one run")
  (check-equal? (map run-text (selected-runs linked 5 6)) '("the docs")))

(test-case "spaces are kept exactly, even doubled or at an edge"
  (define out (toggle-format (list (r " a  b ")) 3 6 'bold))
  (check-equal? (paragraph-text out) " a  b ")
  (check-equal? (paragraph-text (toggle-format out 0 6 'bold)) " a  b "))

(test-case "no word, no change: the same runs come back"
  (define rs (list (r "a") (r "b")))
  (check-eq? (toggle-format rs 1 2 'bold) (toggle-format rs 1 2 'bold) )
  (check-eq? (let ([x (list (r "  "))]) (eq? (toggle-format x 0 2 'bold) x)) #t))

;; ---- on random documents: what is formatted is what is saved and read back ------------------

(test-case "formatting a random paragraph keeps its text, and saving and reading back gives the same runs"
  (define rng (make-pseudo-random-generator))
  (parameterize ([current-pseudo-random-generator rng]) (random-seed 4242))
  (for ([_ 300])
    (define d (string->jdoc (random-docling-string rng)))
    (define blocks (docling-blocks d #:furniture? #t #:invisible? #t))
    (define texts-blocks (filter (lambda (b) (eq? (block-kind b) 'text)) blocks))
    (define b (list-ref texts-blocks (random (length texts-blocks) rng)))
    (define runs (block-runs b))
    (define text (paragraph-text runs))
    (define a (random (add1 (string-length text)) rng))
    (define z (min (string-length text) (+ a (random 12 rng))))
    (define kind (list-ref '(bold italic underline strike super sub) (random 6 rng)))
    (define out (toggle-format runs a z kind))
    (check-equal? (paragraph-text out) text "the text is what it was")
    (define d2 (blocks->jdoc d (for/list ([x blocks]) (if (equal? (block-ref x) (block-ref b)) (struct-copy block b [runs out]) x))))
    (check-equal? (tree-problems d2) '() (format "~s ~a ~a ~a" text a z kind))
    (define b2 (for/first ([x (docling-blocks d2 #:furniture? #t #:invisible? #t)]
                           #:when (and (eq? (block-kind x) 'text) (or (equal? (block-ref x) (block-ref b)) (member (run-ref (car out)) (map run-ref (block-runs x))))))
                 x))
    (check-not-false b2 (format "the paragraph is still there: ~s -> ~s (~a ~a ~a) ~s" runs out a z kind (block-label b)))
    (when b2
      (check-equal? (map (lambda (x) (list (run-text x) (run-bold x) (run-italic x) (run-underline x) (run-strike x) (run-script x) (run-link x)))
                         (block-runs b2))
                    (map (lambda (x) (list (run-text x) (run-bold x) (run-italic x) (run-underline x) (run-strike x) (run-script x) (run-link x)))
                         out)))))

(test-case "a run splits only at a plain space: a tab, a no-break space or a line break next to the word stays"
  (for ([sep (list "\t" " " "\n")])
    (define text (string-append "Hello" sep "big world"))
    (define out (toggle-format (list (r text #:ref "t1")) 7 8 'bold))
    (check-equal? (paragraph-text out) text (format "~s kept" sep))
    (check-equal? (texts out) (list (string-append "Hello" sep "big") "world") (format "~s: the part widens to the space" sep))
    (check-equal? (map run-bold out) '(#t #f)))
  (define out (toggle-format (list (r "say big\tworld" #:ref "t1")) 5 6 'bold))
  (check-equal? (paragraph-text out) "say big\tworld" "a tab after the word stays too")
  (check-equal? (texts out) '("say" "big\tworld")))
