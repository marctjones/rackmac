#lang racket/base
;; Where the caret is in a text and how much is selected, in the status line, and the two commands that a click there runs: Go to Line and
;; Word Count (rackmac #897).
(require racket/contract/base racket/string
         (only-in "../rally/rally/main.rkt" ask-choice call-soon)
         (only-in "../rally/rally/editor.rkt" rope->string rope-length rope-line->offset rope-line-count rope-offset->line rope-ref-string sel-range-from sel-range-head
                  sel-range-to selection-cursor selection-main selection-ranges)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/text.rkt" document-text [document? text?])
         "document-pane.rkt" (only-in "entries.rkt" menu-item status-segment) "jumps.rkt" (only-in "menus.rkt") (only-in "status.rkt") "workspace.rkt")
(provide go-to-line word-count
         (contract-out
          ;; characters: without line breaks
          [struct counts ([words exact-nonnegative-integer?] [characters exact-nonnegative-integer?] [without-spaces exact-nonnegative-integer?]
                          [paragraphs exact-nonnegative-integer?])]
          ;; lines?: whether each line is a paragraph, and not what stands between empty lines
          [count-text (->* (string?) (#:lines? any/c) counts?)]))

;; ---- counting ---------------------------------------------------------------------------------------

(struct counts (words characters without-spaces paragraphs) #:transparent)

;; Chinese and Japanese are written without spaces, and each character counts as a word there, as Word has it.
(define (counts-alone? c)
  (define n (char->integer c))
  (or (<= #x3040 n #x30FF) (<= #x3400 n #x4DBF) (<= #x4E00 n #x9FFF) (<= #xF900 n #xFAFF) (<= #x20000 n #x3FFFF)))

;; A word is what stands between spaces and has a letter or a digit, so the marks of a list or a heading are none.
(define (count-text s #:lines? [lines? #f])
  (define-values (words characters without paragraphs _in-word? _in-paragraph? _empty?)
    (for/fold ([words 0] [characters 0] [without 0] [paragraphs 0] [in-word? #f] [in-paragraph? #f] [empty? #t]) ([c (in-string s)])
      (cond
        [(char=? c #\return) (values words characters without paragraphs in-word? in-paragraph? empty?)]      ; of a line end of two characters
        [(char=? c #\newline)
         (values words characters without paragraphs #f (and in-paragraph? (not lines?) (not empty?)) #t)]
        [(char-whitespace? c) (values words (add1 characters) without paragraphs #f in-paragraph? empty?)]
        [else
         (define-values (alone? letter?) (values (counts-alone? c) (or (char-alphabetic? c) (char-numeric? c))))
         (values (if (or alone? (and letter? (not in-word?))) (add1 words) words)
                 (add1 characters) (add1 without)
                 (if in-paragraph? paragraphs (add1 paragraphs))
                 (and (not alone?) (or in-word? letter?)) #t #f)])))
  (counts words characters without paragraphs))

;; What stands at the top of a note about it is not part of its words.
(define (without-front-matter s) (regexp-replace #px"^---[ \t]*\r?\n(?s:.*?)\n(?:---|[.]{3})[ \t]*(?:\r?\n|$)" s ""))

;; ---- of a view --------------------------------------------------------------------------------------

;; The selection of a view that shows a text, or #f: a table or a page has places of its own.
(define (selection-in-text ctx)
  (define view (context-view ctx))
  (and view (text? (context-value ctx)) (not (shows-own-view? (context-workspace ctx) view))
       (view-state-selection (view-of (context-workspace ctx) view))))
(define (in-text? ctx) (and (selection-in-text ctx) #t))
(define (text-of ctx) (document-text (context-value ctx)))
(define (selected-parts ctx)
  (for/list ([r (in-list (selection-ranges (selection-in-text ctx)))] #:unless (= (sel-range-from r) (sel-range-to r))) (cons (sel-range-from r) (sel-range-to r))))
;; Several selections are counted as if there were a line break between them.
(define (selected-text ctx) (string-join (for/list ([p (in-list (selected-parts ctx))]) (rope-ref-string (text-of ctx) (car p) (cdr p))) "\n"))

(define (line-at ctx) (rope-offset->line (text-of ctx) (sel-range-head (selection-main (selection-in-text ctx)))))
(define (caret-place ctx)
  (define selection (selection-in-text ctx))
  (and selection
       (let ([line (line-at ctx)])
         (format "Ln ~a, Col ~a" line (add1 (- (sel-range-head (selection-main selection)) (rope-line->offset (text-of ctx) line)))))))

;; The line is made again at each move of the caret, so a very long selection is left to the command.
(define most-counted 200000)
(define (words-selected ctx)
  (define parts (if (in-text? ctx) (selected-parts ctx) '()))
  (and (pair? parts) (<= (for/sum ([p (in-list parts)]) (- (cdr p) (car p))) most-counted)
       (counted (counts-words (count-text (selected-text ctx))) "word")))

;; ---- the commands -----------------------------------------------------------------------------------

(define-command (go-to-line [line number-type #:prompt "Go to line" #:default line-at])
  #:title "Go to &Line\u2026" #:help "Puts the caret at the start of the line with this number." #:applies in-text? #:repeatable? #f
  (let ([t (text-of ctx)] [view (context-view ctx)])
    (unless (and (exact-integer? line) (positive? line)) (raise-user-error "Type the number of a line, such as 12."))
    ;; past the end is the last line
    (define at (rope-line->offset t (min line (rope-line-count t))))
    (leaving!)
    (call-soon (lambda () (when (view-of (current-workspace) view) (update-view! view #:selection (selection-cursor at)))))))

(define reading-speed 230)     ; words in a minute
(define-command (word-count)
  #:title "&Word Count\u2026" #:help "Counts the words, characters and paragraphs of what is selected, or of the whole document." #:applies in-text? #:repeatable? #f
  (let* ([some? (pair? (selected-parts ctx))]
         [kind (document-record-kind (context-record ctx))]
         [all (if some? (selected-text ctx) (rope->string (text-of ctx)))]
         [its (count-text (if (and (eq? kind 'markdown) (not some?)) (without-front-matter all) all) #:lines? (not (memq kind '(markdown text))))]
         [words (counts-words its)])
    (define said
      (string-join
       (append (list (counted words "word")
                     (format "~a, ~a without spaces" (counted (counts-characters its) "character") (grouped (counts-without-spaces its)))
                     (counted (counts-paragraphs its) "paragraph"))
               (if (>= words reading-speed) (list (format "About ~a to read" (counted (ceiling (/ words reading-speed)) "minute"))) '()))
       "\n"))
    (call-soon (lambda () (ask-choice #f (if some? "What is selected" "This document") '("OK") void #:detail said)))))

(define (counted n what) (format "~a ~a~a" (grouped n) what (if (= n 1) "" "s")))
;; 12345 -> "12,345"
(define (grouped n) (let loop ([s (number->string n)]) (define next (regexp-replace #px"^(\\d+)(\\d{3})(?=,|$)" s "\\1,\\2")) (if (equal? next s) s (loop next))))

(void
 (register! 'menu-item 'go-to-line (menu-item 'go-to-line 'edit 32 10))
 (register! 'menu-item 'word-count (menu-item 'word-count 'tools 5 10))
 (register! 'status-segment 'words (status-segment words-selected 'word-count 8))
 (register! 'status-segment 'place (status-segment caret-place 'go-to-line 10)))
