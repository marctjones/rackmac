#lang racket/base
;; What an editor asks of a deck (../design.rkt): changes by where the caret is, and what is chosen on a slide as a place in the note.
(require rackunit racket/list racket/string "../design.rkt")

(define note "---\ntitle: Talk\nslides: true\n---\n\n## One\n\n- a **bold** word\n- more\n\n![cat](cat.png)\n\n## Two\n\n| a | b |\n|---|---|\n| 1 | 2 |\n")
(define (at words [in note]) (caar (regexp-match-positions (regexp-quote words) in)))
(define (after result [text note]) (check-pred list? result) (define e (first result)) (string-append (substring text 0 (first e)) (third e) (substring text (second e))))
(define (selected result [text note]) (let ([s (second result)]) (substring (after result text) (car s) (cdr s))))

(test-case "facts"
  (define f (deck-facts-at note (at "more")))
  (check-equal? (list (deck-facts-index f) (deck-facts-count f) (deck-facts-made? f) (deck-facts-layout f) (deck-facts-picture f)) '(1 3 #f text #f))
  (check-true (deck-facts-made? (deck-facts-at note 0)))
  (check-equal? (deck-facts-picture (deck-facts-at note (at "![cat]") (at "\n\n## Two"))) 'in-text)
  (check-false (deck-facts-at "# no deck\n" 0)))

(test-case "changes by the caret"
  (define r (deck-changed note (at "more") (at "more") 'new #f))
  (check-true (string-contains? (after r) "cat.png)\n\n## \n\n- \n\n## Two"))
  (check-equal? (selected r) "")
  (check-true (string-contains? (after (deck-changed note (at "Two") (at "Two") 'color "#002060")) "_backgroundColor: #002060"))
  (define dark (after (deck-changed note (at "Two") (at "Two") 'color "#002060")))
  (check-true (string-contains? dark "_color: #ffffff"))
  (check-equal? (deck-facts-color (deck-facts-at dark (at "Two" dark))) "#002060")
  (check-equal? (after (deck-changed dark (at "Two" dark) (at "Two" dark) 'color #f) dark) note)
  (check-regexp-match "title at the top" (deck-changed note 0 0 'delete))
  (check-regexp-match "\ntheme: gaia\n" (after (deck-changed note 0 0 'theme "gaia")))
  (check-regexp-match "\npaginate: true\n" (after (deck-changed note 0 0 'numbers #t))))

(test-case "a picture stays the chosen one"
  (define p (at "![cat]"))
  (define r (deck-changed note p (+ p 15) 'picture-place 'right))
  (check-equal? (selected r) "![bg right cat](cat.png)")
  (check-equal? (selected (deck-changed note p (+ p 15) 'picture-width 200)) "![w:200 cat](cat.png)")
  (check-regexp-match "Choose a picture" (deck-changed note 0 0 'picture-width 200)))

(test-case "what is chosen on the slide is chosen in the note"
  (define its (deck-place note 1 '(words 1) "a bold word\nmore" 2 6))
  (check-equal? (substring note (car its) (cdr its)) "bold")
  (check-equal? (let ([p (deck-place note 1 '(picture 3 0))]) (substring note (car p) (cdr p))) "![cat](cat.png)")
  (check-false (deck-place note 1 '(words 1) "other" 0 1)))

(test-case "typing on the slide"
  (define r (deck-changed note 0 0 'words 1 '(words 1) "a bold word\nmore" "a bolder word\nmore"))
  (check-equal? (after r) (string-replace note "**bold**" "**bolder**"))
  (check-equal? (after (deck-changed note 0 0 'words 0 '(words "title") "Talk" "Talks")) (string-replace note "Talk" "Talks"))
  (check-equal? (after (deck-changed note 0 0 'delete-shape 1 '(words 1) "a bold word\nmore")) (string-replace note "- a **bold** word\n- more\n\n" "")))
