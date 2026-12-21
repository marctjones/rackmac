#lang racket/base
;; List items on a Docling page (docs/DOCLING-MODE-DESIGN.md §3 rule 5; dl-lists): a new item gets a
;; suggested marker in the pattern of the one it follows, no marker changes unless the person runs
;; Renumber List, and Renumber List rewrites only the list the caret is in.
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/file racket/class racket/list racket/string  racket/runtime-path
         "../rackmac/editor.rkt" "../rackmac/modes.rkt" "../rackmac/ext/docling/lang-docling.rkt" "../rackmac/command.rkt"
         "../rackmac/ext/docling/docling-view.rkt" "docling-page-util.rkt"
         "../rackmac/ext/docling/model/json.rkt" "../rackmac/ext/docling/model/model.rkt" "../rackmac/ext/docling/model/sync.rkt"
         "../rackmac/ext/docling/model/markers.rkt" "../rackmac/ext/docling/model/structure.rkt")

(define dir (make-temporary-file "rackmac-docling-lists~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string dir)))
(define-runtime-path fixtures "data/docling")
(define (open name)
  (define p (make-temporary-file (string-append "~a-" name) #f dir))
  (delete-file p)
  (copy-file (build-path fixtures name) p)
  (define b (open-file! p))
  (set-current-buffer! b)
  b)
(define (original-bytes name) (file->bytes (build-path fixtures name)))
(define (saved b) (string->jdoc (bytes->string/utf-8 (send b file-bytes))))
(define (blocks b) (docling-blocks (saved b) #:furniture? #t #:invisible? #t))
(define (items b) (for/list ([x (blocks b)] #:when (equal? (block-label x) "list_item"))
                    (cons (block-marker x) (apply string-append (map run-text (block-runs x))))))
(define (markers b) (map car (items b)))
(define (pos-of b str)
  (define m (regexp-match-positions (regexp-quote str) (page-chars b)))
  (and m (caar m)))
(define (sound? b) (null? (tree-problems (saved b))))

(define odt "text_document_01.odt.json")
(define resumed "docx_list_resumed_numbering.docx.json")

;; ---- the patterns --------------------------------------------------------------------------

(test-case "the next marker follows the pattern of the one before"
  (for ([c '(("1." "2.") ("9." "10.") ("3)" "4)") ("(7)" "(8)") ("a." "b.") ("(b)" "(c)") ("C." "D.") ("z." "aa.")
             ("ii." "iii.") ("iv)" "v)") ("IX." "X.") ("•" "•") ("-" "-") ("" "") ("§" "§") ("1.1" "1.1"))])      ; a marker that is not a single count is left as it is
    (check-equal? (next-marker (car c)) (cadr c) (car c)))
  (check-equal? (next-marker "i." #f) "j." "a lone i is a letter unless the list says otherwise")
  (check-equal? (next-marker "i." #t) "ii."))

(test-case "renumbering counts from the first number in its pattern"
  (check-equal? (renumber-markers "1." 3) '("1." "2." "3."))
  (check-equal? (renumber-markers "5)" 3) '("5)" "6)" "7)"))
  (check-equal? (renumber-markers "(a)" 3) '("(a)" "(b)" "(c)"))
  (check-equal? (renumber-markers "" 2) '("1." "2.") "no pattern: the usual one")
  (check-equal? (renumber-markers "I." 4 #t) '("I." "II." "III." "IV.") "with the hint, a lone I is a numeral")
  (check-equal? (renumber-markers "I." 3) '("I." "J." "K.") "without it, a letter")
  )

;; ---- on the page -----------------------------------------------------------------------------

(test-case "Enter in a numbered item suggests the next number and renumbers nothing"
  (define b (open odt))
  (check-equal? (markers b) '("1." "2." "" "" "" "" "3." ""))
  (send (pg b) set-position (+ (pos-of b "numbered list 1") 15))          ; the end of the item
  (run-command 'docling-enter)
  (check-true (sound? b))
  (check-equal? (map car (take (items b) 4)) '("1." "2." "2." "")
                "the new item says 2., the old second item still says 2.: nothing renumbered")
  (check-equal? (markers b) '("1." "2." "2." "" "" "" "" "3." ""))
  (check-equal? (cdr (cadr (items b))) "" "the new item is empty")
  (define it (docling-item (saved b) (block-ref (cadr (blocks b)))))
  (void it))

(test-case "Enter in a bullet gives a bullet"
  (define b (open odt))
  (send (pg b) set-position (+ (pos-of b "bullet list 2.1") 3))
  (run-command 'docling-enter)
  (check-equal? (markers b) '("1." "2." "" "" "" "" "" "3." "")))

(test-case "Renumber List rewrites that list only, in one undo step"
  (define b (open odt))
  (send (pg b) set-position (+ (pos-of b "numbered list 1") 15))
  (run-command 'docling-enter)
  (define split-bytes (send b file-bytes))
  (send (pg b) set-position (+ (pos-of b "numbered list 3") 2))
  (check-true (command-enabled? (find-command 'docling-renumber-list)))
  (run-command 'docling-renumber-list)
  (check-equal? (markers b) '("1." "2." "3." "" "" "" "" "4." "")
                "the list's numbered items count again; the sublists are other lists")
  (check-true (sound? b))
  (send (pg b) undo)
  (check-equal? (send b file-bytes) split-bytes))

(test-case "Renumber List keeps the number the list starts at, and leaves bullets in the group alone"
  (define b (open resumed))
  (check-equal? (markers b) '("1." "2." "" "" "3."))
  (send (pg b) set-position (+ (pos-of b "Second ordered item") 2))
  (run-command 'docling-renumber-list)
  (check-equal? (markers b) '("1." "2." "" "" "3.") "already counting: the file is as it was")
  (check-equal? (send b file-bytes) (original-bytes resumed))
  ;; start the list at 5 by hand, then renumber
  (send (pg b) set-position (+ (pos-of b "First ordered item") 2))
  (run-command 'docling-type-text)
  (run-command 'docling-type-list-item)
  (run-command 'docling-list-numbered)
  (run-command 'docling-renumber-list)
  (check-true (sound? b)))

(test-case "Renumber List is off outside a list item, and when the caret is on a heading"
  (define b (open odt))
  (send (pg b) set-position (+ (pos-of b "Subtitle") 2))
  (check-false (command-enabled? (find-command 'docling-renumber-list))))

(test-case "Make Numbered and Make Bulleted change the one item and nothing else"
  (define b (open odt))
  (send (pg b) set-position (+ (pos-of b "bullet list 2.2.1") 2))
  (run-command 'docling-list-numbered)
  (check-equal? (markers b) '("1." "2." "" "" "1." "" "3." "")
                "alone in its list, the first number")
  (define d (saved b))
  (run-command 'docling-list-bulleted)
  (check-equal? (send b file-bytes) (original-bytes odt) "back to a bullet is the original")
  (send (pg b) set-position (+ (pos-of b "bullet list 2.2") 2))
  (run-command 'docling-list-numbered)
  (check-equal? (markers b) '("1." "2." "" "1." "" "" "3." "") "numbered like the item before it would be, here the first"))

(test-case "a list item made from a paragraph has no marker until asked, and a numbered one follows its neighbour"
  (define b (open odt))
  (send (pg b) set-position (+ (pos-of b "Contrary to popular belief, Lorem Ipsum is not simply random text. It has") 3))
  (run-command 'docling-type-list-item)
  (check-true (sound? b))
  (check-equal? (markers b) '("" "1." "2." "" "" "" "" "3." "")
                "a paragraph made a list item has no marker (and is not numbered); the lists are unchanged"))

;; ---- the pure commands on random documents ------------------------------------------------------

(require "docling-gen.rkt")
(test-case "after Enter in any numbered item, Renumber List makes its list count again, and only its list"
  (define rng (make-pseudo-random-generator))
  (parameterize ([current-pseudo-random-generator rng]) (random-seed 2026))
  (define tried 0)
  (for ([_ 200])
    (define d (string->jdoc (random-docling-string rng)))
    (define bs (docling-blocks d #:furniture? #t #:invisible? #t))
    (define es (map (lambda (b) (entry b #f)) bs))
    (define numbered (for/list ([b bs] [i (in-naturals)] #:when (and (equal? (block-label b) "list_item") (block-enumerated b))) i))
    (unless (null? numbered)
      (set! tried (add1 tried))
      (define i (list-ref numbered (random (length numbered) rng)))
      (define split (split-entry d es i 0 0))      ; Enter at the start of the first run: an empty item before it
      (define after (renumber-list d split i))
      (define (parent-of e)
        (define r (block-ref (entry-block e)))
        (if (regexp-match? #rx"^#/" r)
            (jref (jref (docling-item d r) "parent") "$ref")
            (place-parent (entry-place e))))
      (define par (parent-of (list-ref es i)))
      (define mine (for/list ([e after] #:when (and (equal? (block-label (entry-block e)) "list_item") (equal? (parent-of e) par)))
                     (block-marker (entry-block e))))
      (check-equal? mine (for/list ([k (in-range 1 (add1 (length mine)))]) (format "~a." k)) "that list counts again")
      (define others (for/list ([e after] #:when (and (equal? (block-label (entry-block e)) "list_item") (not (equal? (parent-of e) par))))
                       (block-marker (entry-block e))))
      (check-equal? others (for/list ([e es] #:when (and (equal? (block-label (entry-block e)) "list_item")
                                                         (not (equal? (parent-of e) par))))
                             (block-marker (entry-block e)))
                    "other lists are as they were")
      ;; nothing outside list items changed, and the number of entries is one more
      (check-equal? (length after) (add1 (length es)))
      (check-equal? (for/list ([e after] #:unless (equal? (block-label (entry-block e)) "list_item")) (block-label (entry-block e)))
                    (for/list ([e es] #:unless (equal? (block-label (entry-block e)) "list_item")) (block-label (entry-block e))))))
  (check-true (> tried 20) "enough documents had numbered items"))
