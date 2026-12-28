#lang racket/base
;; Footnotes in a note as a person makes and follows them (rackmac #963): Insert Footnote, and the way from a raised number to its words and back.
(provide add-markdown-footnotes!)
(require racket/list
         (only-in "../rally/rally/editor.rkt" rope->string sel-range-to selection-cursor selection-main selection-single)
         (except-in "../rackmac-kernel/main.rkt" register! define-command) "markdown-as-shell.rkt" (only-in "../rackmac-kernel/part/text.rkt" document-text)
         (prefix-in md: "../rackmac-markdown/main.rkt") "../rackmac-markdown/footnotes.rkt" (only-in "../rackmac-markdown/headings.rkt" inlines->text)
         (only-in "commands.rkt" edit-document! read-only-document?) "entries.rkt" "jumps.rkt" (only-in "links.rkt") "markdown-parse.rkt" "menus.rkt" "workspace.rkt")

(define here (in-kind 'markdown))
(define (in-note? ctx) (and (context-view ctx) (context-record ctx) #t))
(define (view-now ctx) (view-of (context-workspace ctx) (context-view ctx)))
(define (caret ctx) (sel-range-to (selection-main (or (view-state-selection (view-now ctx)) (selection-cursor 0)))))
(define (show! ctx selection) (arrange! (view-change (context-view ctx) (with-view (view-now ctx) #:selection selection))))

;; The footnotes go at the end of the note, one on each line, where the caret then waits for the words.
(define (insert! ctx)
  (define text (rope->string (document-text (context-value ctx))))
  (define at (caret ctx))
  (define number (add1 (apply max 0 (map (lambda (m) (string->number (second m))) (regexp-match* #px"\\[\\^([0-9]{1,6})\\]" text #:match-select values)))))
  (define line (if (regexp-match? #rx"\r\n" text) "\r\n" "\n"))
  (define mark (format "[^~a]" number))
  (define end (caar (regexp-match-positions #px"(?:\r?\n\\s*)?$" text)))       ; before its empty lines
  (define after-another? (regexp-match? #px"(?:^|\n)\\[\\^[^]\\s]+\\]:[^\n]*$" (substring text 0 end)))
  (define words (string-append (if after-another? line (string-append line line)) mark ": "))
  (define size (string-length text))
  (define edits
    (if (< at end)
        (list (list at at mark) (list end size (string-append words line)))
        (list (list at size (string-append mark words line)))))
  (edit-document! ctx edits #:label "Insert Footnote")
  (show! ctx (selection-cursor (+ (if (< at end) end at) (string-length mark) (string-length words)))))

;; Where the mark at a place leads, as (list place mark footnote): from the text to the words, and from there to the first mark.
(define (way-from doc position)
  (define mark (footnote-ref-at doc position))
  (define all (and mark (document-footnotes doc)))
  (define its (and mark (footnote-of all mark)))
  (cond [(not its) #f]
        [(footnote-start? all mark) (and (footnote-cited its) (list (footnote-cited its) mark #f))]
        [else (define words (footnote-words its))
              (list (if (pair? words) (md:inline-start (first words)) (add1 (md:inline-end (footnote-mark its)))) mark its)]))

(define (add-markdown-footnotes!)
(define-command (insert-footnote)
  #:title "Insert &Footnote" #:help "Puts the number of a new footnote here, and goes to the end of the note for its words." #:repeatable? #f
  #:applies (lambda (ctx) (and (in-note? ctx) (not (read-only-document? (context-record ctx))))) #:scope here
  (insert! ctx))
(define-command (go-to-footnote [position number-type #:optional])
  #:title "Go to Footnote" #:help "Goes from the number of a footnote to its words, and from there back to the text." #:repeatable? #f
  #:applies in-note? #:scope here
  (let* ([doc (parsed (context-value ctx))] [at (or position (caret ctx))]
         [way (or (way-from doc at) (and (not position) (positive? at) (way-from doc (sub1 at))))])
    (unless way (raise-user-error "There is no footnote here."))
    (leaving!)
    (show! ctx (selection-cursor (first way)))))
(void (register! 'menu-item 'insert-footnote (menu-item 'insert-footnote 'format 50 30) #:scope here)
      (register! 'key-binding (key-chord "Mod+Alt+F") (invocation-template 'insert-footnote '()) #:scope here)
      ;; what a pointer that rests on the number is told are the words
      (register! 'text-links 'markdown-footnotes
                 (lambda (record position)
                   (define way (way-from (parsed (document-record-value record)) position))
                   (and way (command-link (md:inline-start (second way)) (md:inline-end (second way)) (if (third way) (inlines->text (footnote-words (third way))) "Back to the text") ""
                                          'go-to-footnote (list position))))
                 #:scope here)))
