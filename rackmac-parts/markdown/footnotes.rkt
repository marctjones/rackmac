#lang rackmac/part
;; Footnotes in a note as a person makes and follows them (rackmac #963): Insert Footnote, and the way from a raised number to its words and back.
(require racket/list rackmac/documents rackmac/markdown rackmac/shell rackmac/text "editing.rkt")
(provide add-footnotes!)

(define (caret ctx) (let-values ([(_from to) (selected ctx)]) to))

;; The footnotes go at the end of the note, one on each line, where the caret then waits for the words.
(define (insert! ctx)
  (define text (rope->string (text-in ctx)))
  (define at (caret ctx))
  (define number (add1 (apply max 0 (map (lambda (m) (string->number (second m))) (regexp-match* #px"\\[\\^([0-9]{1,6})\\]" text #:match-select values)))))
  (define line (if (regexp-match? #rx"\r\n" text) "\r\n" "\n"))
  (define mark (format "[^~a]" number))
  (define end (caar (regexp-match-positions #px"(?:\r?\n\\s*)?$" text)))       ; before its empty lines
  (define after-another? (regexp-match? #px"(?:^|\n)\\[\\^[^]\\s]+\\]:[^\n]*$" (substring text 0 end)))
  (define words (string-append (if after-another? line (string-append line line)) mark ": "))
  (define size (string-length text))
  (change! ctx
           (if (< at end)
               (list (list at at mark) (list end size (string-append words line)))
               (list (list at size (string-append mark words line))))
           #:label "Insert Footnote")
  (select! ctx (+ (if (< at end) end at) (string-length mark) (string-length words))))

;; Where the mark at a place leads, as (list place mark footnote): from the text to the words, and from there to the first mark.
(define (way-from doc position)
  (define mark (footnote-ref-at doc position))
  (define all (and mark (document-footnotes doc)))
  (define its (and mark (footnote-of all mark)))
  (cond [(not its) #f]
        [(footnote-start? all mark) (and (footnote-cited its) (list (footnote-cited its) mark #f))]
        [else (define words (footnote-words its))
              (list (if (pair? words) (md:inline-start (first words)) (add1 (md:inline-end (footnote-mark its)))) mark its)]))

(define (follow! ctx position)
  (define doc (tree-in ctx))
  (define at (or position (caret ctx)))
  (define way (or (way-from doc at) (and (not position) (positive? at) (way-from doc (sub1 at)))))
  (unless way (error "There is no footnote here."))
  (select! ctx (first way) #:jump? #t))

(define (add-footnotes!)
  (register! 'command 'insert-footnote
             (make-command 'insert-footnote insert! #:title "Insert &Footnote" #:help "Puts the number of a new footnote here, and goes to the end of the note for its words."
                           #:repeatable? #f #:applies in-writable-note?)
             #:scope here)
  (register! 'command 'go-to-footnote
             (make-command 'go-to-footnote follow! #:title "Go to Footnote" #:help "Goes from the number of a footnote to its words, and from there back to the text."
                           #:repeatable? #f #:applies in-note? #:arguments (list (make-argument 'position number-type #:optional? #t)))
             #:scope here)
  (register! 'menu-item 'insert-footnote (menu-item 'insert-footnote 'format 50 30) #:scope here)
  (register! 'key-binding (key-chord "Mod+Alt+F") (invocation-template 'insert-footnote '()) #:scope here)
  ;; what a pointer that rests on the number is told are the words
  (register! 'text-links 'markdown-footnotes
             (lambda (record position)
               (define way (way-from (parsed (document-record-value record)) position))
               (and way (command-link (md:inline-start (second way)) (md:inline-end (second way)) (if (third way) (inlines->text (footnote-words (third way))) "Back to the text") ""
                                      'go-to-footnote (list position))))
             #:scope here))
