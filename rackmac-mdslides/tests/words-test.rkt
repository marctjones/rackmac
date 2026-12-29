#lang racket/base
;; Typing on a slide of a Markdown deck (../words.rkt): the note says what the slide shows, and nothing else in it changes.
(require rackunit rackcheck racket/list racket/string "../main.rkt" "../places.rkt" "../words.rkt")

(define head "---\nslides: true\n---\n\n")
(define (deck s) (read-md-deck (string-append head s)))
;; The words of the shape that begins with the block of the slide's n-th line, as a slide shows them.
(define (lines-of t [index 0]) (slide-lines t (slide-chunk t index)))
(define (changed s first-words shown wanted #:slide [index 0])
  (define t (deck s))
  (define l (findf (lambda (l) (string=? (string-trim (line-words l)) (string-trim first-words))) (lines-of t index)))
  (define made (with-shape-words t index (line-id l) shown wanted))
  (check-equal? (substring made 0 (string-length head)) head)
  (substring made (string-length head)))
(define-check (becomes s shown wanted now)
  (define made (changed s (car (string-split shown "\n" #:trim? #f)) shown wanted))
  (unless (equal? made now) (with-check-info (['is made] ['wanted now]) (fail-check))))

(test-case "a letter typed at the end, in the middle and at the start of a title"
  (becomes "## Plan\n\n- One\n" "Plan" "Plans" "## Plans\n\n- One\n")
  (becomes "## Plan\n" "Plan" "Plan " "## Plan \n")
  (becomes "## Plan \n" "Plan " "Plan B" "## Plan B\n")
  (becomes "## Plan ##\n" "Plan" "A Plan" "## A Plan ##\n")
  (check-equal? (changed "## \n\n- \n" "" "" "New") "## New\n\n- \n"))

(test-case "Return makes another item, and an empty one is an item too"
  (becomes "- One\n- Two\n" "One\nTwo" "One\n\nTwo" "- One\n- \n- Two\n")
  (becomes "- One\n- \n- Two\n" "One\n\nTwo" "One\nand\nTwo" "- One\n- and\n- Two\n")
  (becomes "1. One\n2. Two\n" "One\nTwo" "One\nTwo\nThree" "1. One\n2. Two\n3. Three\n")
  (becomes "- [x] One\n" "One" "One\nTwo" "- [x] One\n- [ ] Two\n")
  (becomes "- One\n\n- Two\n" "One\nTwo" "One\nTwo\nThree" "- One\n\n- Two\n\n- Three\n")
  (becomes "- One\n  - In\n" "One\nIn" "One\nIn\nMore" "- One\n  - In\n  - More\n")
  (becomes "- Onetwo\n" "Onetwo" "One\ntwo" "- One\n- two\n"))

(test-case "a paragraph is cut in two, and two are made one"
  (becomes "Hello there.\n\nMore\n" "Hello there.\nMore" "Hello\nthere.\nMore" "Hello\n\nthere.\n\nMore\n")
  (becomes "Hello\n\nMore\n" "Hello\nMore" "HelloMore" "HelloMore\n")
  (becomes "Hello  \nMore\n" "Hello\nMore" "Hello, More" "Hello, More\n")
  (becomes "> Hello\n" "Hello" "Hello\nMore" "> Hello\n>\n> More\n")
  (becomes "- One\n- Two\n- Three\n" "One\nTwo\nThree" "One\nThree" "- One\n- Three\n")
  (becomes "- One\n- Two\n" "One\nTwo" "Two" "- Two\n")
  ;; an empty line that Markdown has no words for is not written
  (becomes "Hello\n" "Hello" "Hello\n" "Hello\n")
  (becomes "Hello\n" "Hello\n" "Hello\nMore" "Hello\n\nMore\n"))

(test-case "bold words stay bold, and what is typed beside them looks like the letter before it"
  (becomes "A **bold** word\n" "A bold word" "A bolder word" "A **bolder** word\n")
  (becomes "A **bold** word\n" "A bold word" "A word" "A word\n")
  (becomes "A **bold** word\n" "A bold word" "A big word" "A **big** word\n")
  (becomes "**bold**\n" "bold" "bold " "**bold** \n")
  (becomes "**bold**\n" "bold" "bo\nld" "**bo**\n\n**ld**\n")
  (becomes "See [the site](http://x.y)\n" "See the site" "See the site!" "See [the site](http://x.y)!\n")
  (becomes "See [the site](http://x.y)\n" "See the site" "See the web site" "See [the web site](http://x.y)\n")
  (becomes "A `code` word\n" "A code word" "A cod word" "A `cod` word\n"))

(test-case "a sign that would be a mark is a letter"
  (becomes "2 \n" "2" "2 * 3" "2 * 3\n")
  (becomes "a *b\n" "a *b" "a *b*" "a *b\\*\n")
  (becomes "One\n" "One" "- One" "\\- One\n")
  (becomes "One\n" "One" "# One" "\\# One\n")
  (becomes "1\n" "1" "1. x" "1\\. x\n")
  (becomes "a\\*b\n" "a*b" "ab" "ab\n")
  (becomes "a &amp; b\n" "a & b" "a b" "a b\n"))

(test-case "code is as it is typed"
  (becomes "```\na *b*\n\nc\n```\n" "a *b*\n\nc" "a *b*\n  x\nc" "```\na *b*\n  x\nc\n```\n")
  (becomes "```\na\n```\n" "a" "a\n" "```\na\n\n```\n"))

(test-case "a cell of a table"
  (becomes "| a | b |\n|---|---|\n| c | d |\n" "c" "cat" "| a | b |\n|---|---|\n| cat | d |\n")
  (becomes "| a | b |\n|---|---|\n| c | d |\n" "d" "d|e" "| a | b |\n|---|---|\n| c | d\\|e |\n")
  (check-exn #rx"one line" (lambda () (changed "| a |\n|---|\n| c |\n" "c" "c" "c\nd"))))

(test-case "notes: pandoc's, and Marp's comments"
  (becomes "## A\n\n::: notes\nSay it\n:::\n" "Say it" "Say it now" "## A\n\n::: notes\nSay it now\n:::\n")
  (define t (read-md-deck "---\nmarp: true\n---\n# A\n\n<!-- _class: lead -->\n<!-- Say *it* -->\n\n---\n\n# B\n"))
  (define l (last (lines-of t)))
  (check-equal? (line-words l) "Say *it*")
  (check-equal? (with-shape-words t 0 (line-id l) "Say *it*" "Say *it*\nnow")
                "---\nmarp: true\n---\n# A\n\n<!-- _class: lead -->\n<!-- Say *it*\nnow -->\n\n---\n\n# B\n"))

(test-case "a comment before the words does not move them, nor another slide"
  (check-equal? (changed "# One\n\n# Two\n\n<!-- a remark -->\n\nWords <!-- b --> here\n" "Words here" "Words here" "Words there" #:slide 1)
                "# One\n\n# Two\n\n<!-- a remark -->\n\nWords t<!-- b --> here\n"))

(test-case "a picture between words stays"
  (becomes "One ![p](p.png) two\n" "One  two" "One" "One![p](p.png)\n"))

(test-case "the title slide is written in the note's first lines"
  (define t (read-md-deck "---\ntitle: Plans\nauthor: Ann\nslides: true\n---\n\n# A\n"))
  (check-true (title-slide-made? t))
  (check-equal? (with-shape-words t 0 "title" "Plans" "Plans: all") "---\ntitle: \"Plans: all\"\nauthor: Ann\nslides: true\n---\n\n# A\n")
  (check-equal? (with-shape-words t 0 "author" "Ann" "Bob") "---\ntitle: Plans\nauthor: Bob\nslides: true\n---\n\n# A\n")
  (check-equal? (md-deck-text (read-md-deck (with-shape-words t 1 0 "A" "Ab"))) "---\ntitle: Plans\nauthor: Ann\nslides: true\n---\n\n# Ab\n"))

(test-case "lines end as the note's do"
  (define t (read-md-deck "---\r\nslides: true\r\n---\r\n\r\n- One\r\n- Two\r\n"))
  (check-equal? (map line-words (lines-of t)) '("One" "Two"))
  (check-equal? (with-shape-words t 0 (line-id (car (lines-of t))) "One\nTwo" "One\nX\nTwo") "---\r\nslides: true\r\n---\r\n\r\n- One\r\n- X\r\n- Two\r\n"))

(test-case "where the caret is in the note"
  (define t (deck "A **bold** word\n\n- x\n"))
  (define ls (shape-lines (lines-of t) (line-id (car (lines-of t))) "A bold word\n\nx"))
  (define (place from [to from]) (let ([p (shape-place ls "A bold word\n\nx" from to)]) (cons (- (car p) (string-length head)) (- (cdr p) (string-length head)))))
  (check-equal? (place 2 6) '(4 . 8))
  (check-equal? (place 0) '(0 . 0))
  (check-equal? (place 11) '(15 . 15))
  (check-equal? (place 14) '(20 . 20)))

(test-case "words that are others by now are refused"
  (check-exn #rx"changed since" (lambda () (changed "Hello\n" "Hello" "Bye" "Byes"))))

;; Whatever is typed, taken out or pasted: the note says it, or the change is refused and nothing happens.
(define gen:shape
  (gen:one-of '("Some **bold** words here." "- one\n- *two* three\n  - four `x` y\n- five" "1. first\n2. second [link](http://a.b/c) more" "> Said by\n> somebody **else**"
                "One\n\nTwo &amp; \\*three\\*\n\n- a\n- b" "First  \nsecond ~~line~~" "```\ncode *here*\n\nand there\n```")))
(define gen:typed (gen:one-of '("" "x" " " "\n" "a b" "*" "_y_" "# " "- " "\nnew\nlines" "`" "<b>" "&amp;" "1. " "|" "---" "[a](b)" "\\")))
(test-case "any change of one stretch"
  (define refused 0)
  (define total 0)
  (check-property
   (make-config #:tests 1500 #:seed 7)
   (property ([s gen:shape] [typed gen:typed] [p (gen:integer-in 0 100)] [q (gen:integer-in 0 12)])
     (define t (deck (string-append "## Title\n\n" s "\n\n## Next\n\nLast words.\n")))
     (define ls (cdr (lines-of t)))
     (define shown (string-join (map line-words ls) "\n"))
     (define from (quotient (* p (string-length shown)) 100))
     (define to (min (string-length shown) (+ from q)))
     (define wanted (string-append (substring shown 0 from) typed (substring shown to)))
     (define (tidy s) (filter (lambda (l) (not (string=? l ""))) (map string-trim (string-split s "\n"))))
     (set! total (add1 total))
     (define made (with-handlers ([exn:fail:user? (lambda (_) (set! refused (add1 refused)) #f)]) (with-shape-words t 0 (line-id (car ls)) shown wanted)))
     (when made
       (define again (read-md-deck made))
       (define now (lines-of again))
       (check-equal? (tidy (string-join (map line-words (cdr now)) "\n")) (tidy wanted))
       (check-equal? (map line-words (lines-of again 1)) '("Next" "Last words.")))))
  (check-true (< refused (* 0.03 total)) (format "~a of ~a refused" refused total)))
