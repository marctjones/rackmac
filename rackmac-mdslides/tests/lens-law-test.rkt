#lang racket/base
;; The Markdown slides lens keeps its laws (rackmac-lens/state.rkt) on generated decks in both
;; conventions: the text reads and writes back byte for byte; putting back an unedited deck gives the
;; same tree; reordering and deleting slides in the deck writes text that reads back as that deck
;; (compared slide by slide: titles, body text, notes, steps and attributes, since ids are positions).
(require rackunit rackcheck racket/list racket/string
         "../main.rkt" "../../rackmac-slides/main.rkt" "../../rackmac-flow/main.rkt"
         "../../rackmac-lens/main.rkt" "../../rackmac-lens/state.rkt")

(define gen:word (gen:one-of '("alpha" "beta" "gamma" "delta" "two words" "**bold**" "`code`")))
(define gen:body
  (gen:map (gen:list (gen:one-of '("- one\n- two\n" "Some text.\n" "1. first\n2. second\n" "```\ncode\n```\n"
                                   "| a | b |\n| - | - |\n| 1 | 2 |\n" "![a chart](chart.png)\n"))
                     #:max-length 3)
           (lambda (parts) (string-join parts "\n"))))

(define gen:pandoc-slide
  (gen:let ([title gen:word] [body gen:body] [notes (gen:one-of '(#f "Remember this."))]
            [inc gen:boolean] [pause gen:boolean])
    (string-append "## " title "\n\n"
                   (if inc (string-append "::: incremental\n" body "\n:::\n") body)
                   (if pause "\n. . .\n\nAfter the pause.\n" "")
                   (if notes (string-append "\n::: notes\n" notes "\n:::\n") ""))))

(define gen:marp-slide
  (gen:let ([title gen:word] [body gen:body] [notes (gen:one-of '(#f "<!-- Say hello. -->\n"))]
            [dir (gen:one-of '("" "<!-- _class: lead -->\n" "<!-- paginate: false -->\n"))])
    (string-append dir "# " title "\n\n" body (or notes ""))))

(define gen:deck-text
  (gen:choice
   (gen:map (gen:list gen:pandoc-slide #:max-length 5)
            (lambda (ss) (string-append "---\ntitle: A deck\nslide-level: 2\n---\n\n" (string-join ss "\n"))))
   (gen:map (gen:list gen:marp-slide #:max-length 5)
            (lambda (ss) (string-append "---\nmarp: true\n---\n\n" (string-join ss "\n---\n\n"))))))

;; A deck compared without ids (get numbers slides by position).
(define (shape d)
  (for/list ([s (in-list (deck-slides d))])
    (list (slide-layout s) (slide-title s) (slide-text s) (slide-steps s) (slide-attrs s))))

;; An edit the lens can put: a new order of the slides, some deleted; the title slide stays first.
(define (edit rng d)
  (define ss (deck-slides d))
  (define (reorderable?) (not (for/or ([s (in-list ss)]) (hash-has-key? (slide-attrs s) 'paginate))))
  (define-values (fixed movable) (if (and (pair? ss) (= (slide-id (car ss)) 0)) (values (list (car ss)) (cdr ss)) (values '() ss)))
  (and (pair? movable) (reorderable?)
       (let* ([shuffled (shuffle movable)]
              [kept (if (and (> (length shuffled) 1) (zero? (random 3 rng))) (cdr shuffled) shuffled)])
         (struct-copy deck d [slides (append fixed kept)]))))

(define (laws texts)
  (define trees (map read-md-deck texts))
  (append
   (round-trip-failures #:corpus (for/list ([t (in-list texts)] [i (in-naturals)]) (cons i (string->bytes/utf-8 t)))
                        #:read (lambda (bs) (read-md-deck (bytes->string/utf-8 bs)))
                        #:write (lambda (t) (string->bytes/utf-8 (write-md-deck t))))
   (state-lens-law-failures #:corpus trees
                            #:get (lambda (t) (slides-view-deck (slides-lens-get md-slides-lens t)))
                            #:put (lambda (t d) (slides-lens-put md-slides-lens t d))
                            #:edit edit #:seed 741 #:edits 4
                            #:view=? (lambda (a b) (equal? (shape a) (shape b))))))

(test-case "the Markdown slides lens keeps its laws on generated decks"
  (check-property (make-config #:tests 150 #:seed 741)
                  (property ([texts (gen:list gen:deck-text #:max-length 2)])
                    (define fs (laws texts))
                    (check-true (null? fs) (if (null? fs) "" (lens-failure->string (car fs)))))))

(test-case "a note is a deck only when its front matter says so"
  (check-false (read-md-deck "# Notes\n\ntext\n\n---\n\nmore\n"))
  (check-false (read-md-deck "---\ntitle: x\n---\n# A\n"))
  (check-equal? (markdown-deck-mode "---\nmarp: true\n---\n# A\n") 'marp)
  (check-equal? (markdown-deck-mode "---\nslides: true\n---\n# A\n") 'pandoc))

(test-case "a deck whose Marp directives carry to later slides is reordered in its text"
  (define t (read-md-deck "---\nmarp: true\n---\n<!-- class: invert -->\n# A\n\n---\n\n# B\n"))
  (check-regexp-match #rx"carry" (md-deck-reorder-refusal t))
  (define d (slides-view-deck (slides-lens-get md-slides-lens t)))
  (check-exn #rx"carry" (lambda () (slides-lens-put md-slides-lens t (struct-copy deck d [slides (reverse (deck-slides d))])))))

(test-case "put refuses text edits: decks are edited as text"
  (define t (read-md-deck "---\nmarp: true\n---\n# A\n\n---\n\n# B\n"))
  (define d (slides-view-deck (slides-lens-get md-slides-lens t)))
  (define s (car (deck-slides d)))
  (define d2 (struct-copy deck d [slides (cons (struct-copy slide s [layout 'blank]) (cdr (deck-slides d)))]))
  (check-exn #rx"edited as text" (lambda () (slides-lens-put md-slides-lens t d2))))
