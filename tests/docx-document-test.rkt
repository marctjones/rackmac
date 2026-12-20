#lang racket/base
;; The Word document's model side, without the native view (rackmac/docx-document.rkt,
;; rackmac/docx-render.rkt; docs/RICH-DOCUMENTS-DESIGN.md §4.2): the document's text is its
;; projection's lines, table cells row by row; positions and (block-id . offset) locators convert
;; both ways; find and copy work on that text; and each paragraph's and run's look is plain data
;; the view translates (alignment, indents, spacing, line height, tabs, the drawn label; fonts,
;; revisions coloured by author, highlight, super- and subscript).
(require "isolated-home.rkt")   ; first: before any ../rackmac module reads a setting
(require rackunit racket/class racket/list racket/string
         "../rackmac/ext/word/docx-document.rkt" "../rackmac/ext/word/docx-render.rkt"
         (only-in "../rackmac/ext/word/docx-lib.rkt" open-docx para-view span label)
         "../rackmac-docx/tests/build.rkt")

(define tab (new (class object% (super-new) (define/public (read-only-reason) "Read-only."))))

(define (doc body) (new docx-document% [tab tab] [model (open-docx (docx-bytes body))]))
(define (p id text) (format "<w:p w14:paraId=\"~a\"><w:r><w:t xml:space=\"preserve\">~a</w:t></w:r></w:p>" id text))
(define (tc text #:span [span #f] #:merge [merge #f])
  (format "<w:tc><w:tcPr>~a~a</w:tcPr>~a</w:tc>"
          (if span (format "<w:gridSpan w:val=\"~a\"/>" span) "")
          (case merge [(restart) "<w:vMerge w:val=\"restart\"/>"] [(continue) "<w:vMerge/>"] [else ""])
          (if text (p (string-append "C" text) text) "<w:p/>")))

(define d
  (doc (string-append
        (p "1A" "Intro")
        "<w:tbl><w:tr>" (tc "wide" #:span 2) (tc "tall" #:merge 'restart) "</w:tr>"
        "<w:tr>" (tc "a") (tc "b") (tc #f #:merge 'continue) "</w:tr></w:tbl>"
        (p "2B" "After the table"))))

(test-case "the text: one line per paragraph, cells row by row, a merged cell once"
  (check-equal? (send d document-text) "Intro\nwide\ntall\na\nb\nAfter the table")
  (define cells (filter line-cell (send d get-lines)))
  (check-equal? (map line-text cells) '("wide" "tall" "a" "b"))
  (check-equal? (map line-cell cells)
                (list (vector 0 0 0 1 2 3) (vector 0 0 2 2 1 3) (vector 0 1 0 1 1 3) (vector 0 1 1 1 1 3))
                "table, row, column, rows spanned, columns spanned, columns")
  (check-equal? (map line-kind (send d get-lines)) '(para cell cell cell cell para)))

(test-case "positions and (block-id . offset) locators convert both ways"
  (check-equal? (send d position->locator 0) '("1A" . 0))
  (check-equal? (send d position->locator 5) '("1A" . 5) "a line's end belongs to it")
  (check-equal? (send d position->locator 6) '("Cwide" . 0))
  (check-equal? (send d locator->position '("2B" . 3)) (+ 3 (string-length "Intro\nwide\ntall\na\nb\n")))
  (for ([pos (in-range 0 (add1 (send d last-position)))])
    (define loc (send d position->locator pos))
    (check-equal? (send d locator->position loc) pos (format "position ~a" pos)))
  (check-false (send d locator->position '("nope" . 0)))
  (send d set-position 6 12)
  (check-equal? (send d selection-locator) '(("Cwide" . 0) . ("Ctall" . 1))))

(test-case "find and copy work on the document's text"
  (send d set-position 0)
  (check-equal? (send d find-string "table") (+ 10 (string-length "Intro\nwide\ntall\na\nb\n")))
  (check-false (send d find-string "TABLE"))
  (check-equal? (send d find-string "TABLE" 'forward 0 'eof #t #f) (send d find-string "table" 'forward 0))
  (send d set-position (send d last-position))
  (check-equal? (send d find-string "a" 'backward) (- (send d last-position) 4) "the a of \"table\"")
  (define got '())
  (parameterize ([docx-clipboard-writer (lambda (s t) (set! got (cons s got)))])
    (send d set-position 6 15)
    (send d copy))
  (check-equal? got '("wide\ntall"))
  (send d select-all)
  (check-equal? (list (send d get-start-position) (send d get-end-position)) (list 0 (send d last-position)))
  (check-equal? (send d read-only-reason) "Read-only." "the tab's reason")
  (send d insert "x")
  (check-equal? (send d document-text 0 5) "Intro" "read-only: insert changes nothing"))

;; ---- how paragraphs and runs look ------------------------------------------------------------

(define (pv props [lbl #f]) (para-view "p" lbl props "text" '() #f))

(test-case "paragraphs: alignment, indents, spacing, line height, tabs, the label"
  (check-equal? (hash-ref (paragraph-spec (pv (hasheq 'jc "both"))) 'align) 'justified)
  (check-equal? (hash-ref (paragraph-spec (pv (hasheq 'jc "center"))) 'align) 'center)
  (check-equal? (hash-ref (paragraph-spec (pv (hasheq))) 'align) 'left)
  (define s (paragraph-spec (pv (hasheq 'ind-left 1440 'ind-first-line 720 'ind-right 360
                                        'spacing-before 240 'spacing-after 120 'line 480))))
  (check-equal? (map (lambda (k) (hash-ref s k)) '(head-indent first-line-indent tail-indent before after))
                '(72.0 108.0 18.0 12.0 6.0))
  (check-equal? (hash-ref s 'line) '(multiple . 2.0))
  (check-equal? (hash-ref (paragraph-spec (pv (hasheq 'line 300 'line-rule "exact"))) 'line) '(exact . 15.0))
  (check-equal? (hash-ref (paragraph-spec (pv (hasheq 'line 300 'line-rule "atLeast"))) 'line) '(at-least . 15.0))
  (check-equal? (hash-ref (paragraph-spec (pv (hasheq 'tabs '(("right" 9360 "dot") ("clear" 720 #f))))) 'tabs)
                '((468.0 right "dot")))
  ;; a hanging numbered paragraph: the label at the hanging position, the text at the left indent
  (define lbl (label "1.01" 'tab 0 "1" #f "%1.%2" 1))
  (define n (paragraph-spec (pv (hasheq 'ind-left 720 'ind-hanging 720) lbl)))
  (check-equal? (hash-ref n 'label) '("1.01" tab 0.0))
  (check-equal? (hash-ref n 'first-line-indent) 36.0)
  (check-equal? (car (hash-ref (paragraph-spec (pv (hasheq) (label "x" 'tab 0 "1" #t "" 1))) 'label)) "?"
                "a label Rackmac cannot compute shows ?"))

(define (sp props #:status [status 'normal] #:author [author #f])
  (span 0 4 props status author #f #f 'text #f #f))

(test-case "runs: fonts, size, emphasis, colour, highlight, super- and subscript"
  (define r (run-spec (sp (hasheq 'font "Times New Roman" 'size 24 'bold #t 'italic #t 'color "1F3864"
                                  'highlight "yellow" 'vert-align "superscript" 'small-caps #t 'underline "double"))
                      (hash)))
  (check-equal? (map (lambda (k) (hash-ref r k)) '(font size bold italic color background baseline small-caps underline))
                '("Times New Roman" 12.0 #t #t "1F3864" "FFFF00" super #t double))
  (define plain (run-spec (sp (hasheq 'color "auto")) (hash)))
  (check-equal? (hash-ref plain 'size) default-font-size)
  (check-equal? (hash-ref plain 'color) "000000")
  (check-false (hash-ref plain 'underline))
  (check-equal? (hash-ref (run-spec (sp (hasheq 'shading "D9D9D9")) (hash)) 'background) "D9D9D9"))

(test-case "revisions: coloured by author, insertions underlined, deletions struck, moves doubled in green"
  (define spans (list (sp (hasheq) #:status 'ins #:author "Ann") (sp (hasheq)) (sp (hasheq) #:status 'del #:author "Bob")
                      (sp (hasheq) #:status 'del #:author "Ann")))
  (define colors (author-colors spans))
  (check-equal? colors (hash "Ann" (first author-palette) "Bob" (second author-palette)))
  (define ins (run-spec (first spans) colors))
  (check-equal? (list (hash-ref ins 'underline) (hash-ref ins 'underline-color) (hash-ref ins 'color))
                (list 'single (first author-palette) (first author-palette)))
  (define del (run-spec (third spans) colors))
  (check-equal? (list (hash-ref del 'strike) (hash-ref del 'strike-color)) (list 'single (second author-palette)))
  (define from (run-spec (sp (hasheq) #:status 'moveFrom #:author "Ann") colors))
  (define to (run-spec (sp (hasheq) #:status 'moveTo #:author "Ann") colors))
  (check-equal? (list (hash-ref from 'strike) (hash-ref from 'strike-color)) (list 'double move-color))
  (check-equal? (list (hash-ref to 'underline) (hash-ref to 'underline-color)) (list 'double move-color)))
