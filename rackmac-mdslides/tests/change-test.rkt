#lang racket/base
;; What a person does to the slides of a Markdown deck beside typing (../change.rkt): the note stays readable, and nothing else in it changes.
(require rackunit rackcheck racket/list racket/string "../main.rkt" "../places.rkt" "../words.rkt" "../change.rkt")

(define pandoc "---\nslides: true\n---\n\n")
(define marp "---\nmarp: true\n---\n\n")
(define head (make-parameter pandoc))
(define (deck s) (read-md-deck (string-append (head) s)))
(define (rest-of made) (check-equal? (substring made 0 (string-length (head))) (head)) (substring made (string-length (head))))
(define-syntax-rule (one e) (call-with-values (lambda () e) (lambda (made . _at) (rest-of made))))
;; the note, with | where the caret is
(define-syntax-rule (caret e) (let-values ([(made at) e]) (rest-of (string-append (substring made 0 at) "|" (substring made at)))))
(define (with-slide-class* t i class) (read-md-deck (with-slide-class t i class #t)))
(define three "## One\n\n- a\n\n## Two\n\n- b\n\n## Three\n\n- c\n")
(define mthree "# One\n\n- a\n\n---\n\n# Two\n\n- b\n\n---\n\n# Three\n")

(test-case "a new slide has a title and a place for words, and the caret is in its title"
  (check-equal? (caret (with-slide-after (deck three) 0 'text)) "## One\n\n- a\n\n## |\n\n- \n\n## Two\n\n- b\n\n## Three\n\n- c\n")
  (check-equal? (caret (with-slide-after (deck three) 2 'text)) "## One\n\n- a\n\n## Two\n\n- b\n\n## Three\n\n- c\n\n## |\n\n- \n")
  (check-equal? (caret (with-slide-after (deck "") #f 'text)) "# |\n\n- \n")
  (check-equal? (caret (with-slide-after (deck "## One\n") 0 'title)) "## One\n\n## |\n\n<!-- _class: lead -->\n")
  (check-equal? (caret (with-slide-after (deck "## One\n") 0 'two-columns)) "## One\n\n## |\n\n:::: columns\n\n::: column\n\n- \n\n:::\n\n::: column\n\n- \n\n:::\n\n::::\n")
  (parameterize ([head marp])
    (check-equal? (caret (with-slide-after (deck mthree) 0 'text)) "# One\n\n- a\n\n---\n\n# |\n\n- \n\n---\n\n# Two\n\n- b\n\n---\n\n# Three\n")
    (check-equal? (caret (with-slide-after (deck mthree) 2 'text)) (string-append mthree "\n---\n\n# |\n\n- \n"))))

(test-case "slides are copied, taken out and put in another order"
  (check-equal? (caret (with-slide-copied (deck three) 1)) "## One\n\n- a\n\n## Two\n\n- b\n\n|## Two\n\n- b\n\n## Three\n\n- c\n")
  (check-equal? (caret (without-slide (deck three) 1)) "## One\n\n- a\n\n|## Three\n\n- c\n")
  (check-equal? (one (without-slide (deck three) 2)) "## One\n\n- a\n\n## Two\n\n- b\n")
  (check-equal? (one (with-slide-moved (deck three) 0 1)) "## Two\n\n- b\n\n## One\n\n- a\n\n## Three\n\n- c\n")
  (check-equal? (one (with-slide-moved (deck three) 1 1)) three)
  (parameterize ([head marp])
    (check-equal? (one (without-slide (deck mthree) 0)) "# Two\n\n- b\n\n---\n\n# Three\n")
    (check-equal? (one (without-slide (deck mthree) 1)) "# One\n\n- a\n\n---\n\n# Three\n")
    (check-equal? (one (without-slide (deck mthree) 2)) "# One\n\n- a\n\n---\n\n# Two\n\n- b\n")
    (check-equal? (one (with-slide-moved (deck mthree) 0 1)) "# Two\n\n- b\n\n---\n\n# One\n\n- a\n\n---\n\n# Three\n")))

(test-case "the title slide made of the top of the note stays the first"
  (define t (read-md-deck "---\ntitle: Plan\nslides: true\n---\n\n## One\n\n- a\n"))
  (check-exn #rx"title at the top" (lambda () (without-slide t 0)))
  (check-exn #rx"title at the top" (lambda () (with-slide-copied t 0)))
  (define-values (made at) (with-slide-after t 0 'text))
  (check-equal? made "---\ntitle: Plan\nslides: true\n---\n\n## \n\n- \n\n## One\n\n- a\n"))

(test-case "a layout"
  (define (as s layout [i 0]) (rest-of (with-slide-layout (deck s) i layout)))
  (check-equal? (as "## One\n\n- a\n" 'title) "## One\n\n<!-- _class: lead -->\n\n- a\n")
  (check-equal? (as "## One\n\n<!-- _class: lead -->\n\n- a\n" 'text) "## One\n\n- a\n")
  (define two "## One\n\n:::: columns\n\n::: column\n\n- a\n\n:::\n\n::: column\n\n![](p.png)\n\n:::\n\n::::\n")
  (check-equal? (as "## One\n\n- a\n\n![](p.png)\n" 'two-columns) two)
  (check-equal? (as two 'text) "## One\n\n- a\n\n![](p.png)\n\n")
  (check-equal? (as (as "## One\n\n- a\n" 'two-columns) 'text) "## One\n\n- a\n\n")       ; the place to type that the right column had goes with it
  (check-equal? (map (lambda (s) (slide-layout-of (deck s) 0)) (list "## One\n" "## One\n\n<!-- _class: lead -->\n" two)) '(text title two-columns))
  (parameterize ([head marp])
    (check-equal? (slide-layouts-of (deck "# One\n")) '(text title))
    (check-exn #rx"no columns" (lambda () (with-slide-layout (deck "# One\n") 0 'two-columns)))))

(test-case "the look of one slide"
  (define a (with-slide-said (deck three) 1 "backgroundColor" "#ffeecc"))
  (check-equal? (rest-of a) "## One\n\n- a\n\n## Two\n\n<!-- _backgroundColor: #ffeecc -->\n\n- b\n\n## Three\n\n- c\n")
  (check-equal? (slide-said (read-md-deck a) 1 "backgroundColor") "#ffeecc")
  (check-equal? (slide-said (read-md-deck a) 0 "backgroundColor") #f)
  (check-equal? (rest-of (with-slide-said (read-md-deck a) 1 "backgroundColor" #f)) three)
  (define b (with-slide-class (with-slide-class* (deck three) 0 "lead") 0 "invert" #t))
  (check-regexp-match #rx"_class: lead invert" b)
  (check-true (slide-class? (read-md-deck b) 0 "invert"))
  (check-regexp-match #rx"_class: lead -->" (with-slide-class (read-md-deck b) 0 "invert" #f)))

(define (photo-of t) (photo-id (first (slide-photos t (slide-chunk t 0)))))
(test-case "a picture"
  (define s "## One\n\n- a\n\n![A cat](cat.png)\n")
  (define t (deck s))
  (define id (photo-of t))
  (check-equal? (rest-of (with-picture-width t 0 id 0 300)) "## One\n\n- a\n\n![w:300 A cat](cat.png)\n")
  (define left (read-md-deck (with-picture-place t 0 id 0 'left)))
  (check-equal? (rest-of (md-deck-text left)) "## One\n\n- a\n\n![bg left A cat](cat.png)\n")
  (check-equal? (picture-place left 0 (photo-of left) 0) 'left)
  (check-exn #rx"fills its side" (lambda () (with-picture-width left 0 (photo-of left) 0 300)))
  (check-equal? (rest-of (with-picture-place left 0 (photo-of left) 0 'in-text)) s)
  (check-equal? (rest-of (without-picture t 0 id 0)) "## One\n\n- a\n\n")
  (define among (deck "A ![](x.png) b\n"))
  (check-exn #rx"among words" (lambda () (with-picture-place among 0 (photo-of among) 0 'left)))
  (check-equal? (rest-of (without-picture among 0 (photo-of among) 0)) "A  b\n"))

(test-case "words, tables and code go as a whole"
  (define t (deck "## One\n\n- a\n- b\n\n| x | y |\n|---|---|\n| 1 | 2 |\n\n```\ncode\n```\n"))
  (define ls (slide-lines t (slide-chunk t 0)))
  (define (id-of words) (line-id (findf (lambda (l) (string=? (string-trim (line-words l)) words)) ls)))
  (check-equal? (rest-of (without-shape t 0 (id-of "a") "a\nb")) "## One\n\n| x | y |\n|---|---|\n| 1 | 2 |\n\n```\ncode\n```\n")
  (check-equal? (rest-of (without-shape t 0 (id-of "x") "x")) "## One\n\n- a\n- b\n\n```\ncode\n```\n")
  (check-equal? (rest-of (without-shape t 0 (id-of "code") "code")) "## One\n\n- a\n- b\n\n| x | y |\n|---|---|\n| 1 | 2 |\n\n"))

(test-case "a place for more words"
  (define (room s) (let-values ([(made from to) (with-room-for-words (deck s) 0)]) (list (rest-of made) (substring made from to))))
  (check-equal? (room "## One\n\nWords.\n") (list "## One\n\nWords.\n\n- \n" ""))
  (check-equal? (room "## One\n\n- a\n") (list "## One\n\n- a\n- \n" ""))
  (check-equal? (room "## One\n\n<!-- _class: lead -->\n") (list "## One\n\n<!-- _class: lead -->\n\nSubtitle\n" "Subtitle"))
  (check-equal? (room "## One\n\n::: notes\n\nn\n\n:::\n") (list "## One\n\n- \n\n::: notes\n\nn\n\n:::\n" "")))

(test-case "notes"
  (define (noted s was now) (rest-of (with-slide-notes (deck s) 0 was now)))
  (check-equal? (noted "## One\n" "" "Say hello") "## One\n\n::: notes\n\nSay hello\n\n:::\n")
  (check-equal? (noted "## One\n\n::: notes\n\nSay hello\n\n:::\n" "Say hello" "Say hi") "## One\n\n::: notes\n\nSay hi\n\n:::\n")
  (check-equal? (noted "## One\n\n::: notes\n\nSay hello\n\n:::\n" "Say hello" "") "## One\n\n")
  (parameterize ([head marp])
    (check-equal? (noted "# One\n" "" "Say hello") "# One\n\n<!-- Say hello -->\n")
    (check-equal? (noted "# One\n\n<!-- Say hello -->\n" "Say hello" "Say hi") "# One\n\n<!-- Say hi -->\n")
    (check-equal? (noted "# One\n\n<!-- Say hello -->\n" "Say hello" "") "# One\n\n")))

;; Whatever the slides are, a change is of one slide or refused in words.
(define gen:body
  (gen:one-of '("- a\n- b\n" "Words.\n" "![x](x.png)\n" "" "| a | b |\n|---|---|\n| 1 | 2 |\n" "```\n# no\n---\n```\n" "> q\n" "1. a\n\n   b\n" ":::: columns\n\n::: column\n\na\n\n:::\n\n::: column\n\nb\n\n:::\n\n::::\n"
                "<!-- _class: lead -->\n" "::: notes\n\nn\n\n:::\n" "<!-- n -->\n" "### Deep\n\nx\n")))
(define gen:slides (gen:let ([marp? gen:boolean] [n (gen:integer-in 1 4)] [bodies (gen:list gen:body #:max-length 6)] [i gen:natural] [j gen:natural] [what (gen:integer-in 0 8)] [crlf? gen:boolean])
                     (list marp? (for/list ([b (in-list (cons "- z\n" bodies))] [k (in-naturals)]) (if (zero? (modulo (+ k n) 5)) b (format "## S~a\n\n~a" k b))) i j what crlf?)))
(define (texts t) (for/list ([c (in-list (md-deck-slide-chunks t))]) (string-trim (substring (md-deck-text t) (md-chunk-start c) (md-chunk-end c)))))
(define done 0)
(define tried 0)
(check-property
 (make-config #:tests 1500)
 (property ([its gen:slides])
   (define-values (marp? parts i0 j0 what crlf?) (apply values its))
   (define lf (string-append (if marp? marp pandoc) (string-join parts (if marp? "\n---\n\n" "\n"))))
   (define t (read-md-deck (if crlf? (string-replace lf "\n" "\r\n") lf)))
   (define was (texts t))
   (define n (length was))
   (define i (modulo i0 n)) (define j (modulo j0 n))
   (set! tried (add1 tried))
   (with-handlers ([exn:fail:user? void])
     (define made
       (case what
         [(0) (let-values ([(m _) (with-slide-after t i 'text)]) m)]
         [(1) (let-values ([(m _) (with-slide-copied t i)]) m)]
         [(2) (let-values ([(m _) (without-slide t i)]) m)]
         [(3) (let-values ([(m _) (with-slide-moved t i j)]) m)]
         [(4) (with-slide-layout t i 'title)]
         [(5) (with-slide-layout t i (if marp? 'text 'two-columns))]
         [(6) (with-slide-said t i "backgroundColor" "#abcdef")]
         [(7) (let-values ([(m _a _b) (with-room-for-words t i)]) m)]
         [else (with-slide-notes t i "" "A *new* note")]))
     (set! done (add1 done))
     (define now (texts (read-md-deck made)))
     (when crlf? (check-false (regexp-match? #rx"[^\r]\n" made)))
     (case what
       [(0 1) (check-equal? (append (take now (add1 i)) (drop now (+ i 2))) was)]
       [(2) (check-equal? now (append (take was i) (drop was (add1 i))))]
       [(3) (check-equal? (list-ref now j) (list-ref was i)) (check-equal? (sort now string<?) (sort was string<?))]
       [else (check-equal? (length now) n) (for ([a was] [b now] [k (in-naturals)] #:unless (= k i)) (check-equal? a b))]))))
(printf "~a of ~a changes made, the others refused\n" done tried)
