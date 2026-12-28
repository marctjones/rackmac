#lang rackmac/part
;; Marks the words that the system's spelling checker does not know, in notes and plain text, and offers others for them.
(require rackmac/documents rackmac/editor rackmac/shell rackmac/spelling rackmac/text racket/list)
(provide start)

(define (start _grants)
  (register! 'setting 'spelling.check
             (make-setting-spec 'spelling.check boolean? #t #:doc "Whether words that may be misspelled are marked." #:scopes '(document kind folder everywhere)))
  (register! 'settings-item 'spelling.check
             (settings-item "Check spelling" "Marks words that the system's dictionary does not have." "Text" 30 'switch))
  (register! 'derived 'spelling (derived marks 400 #:of 'record #:when 'spelling.check #:paper? #f) #:doc "The words that may be misspelled.")
  (register! 'selection-decorations 'spelling shown)

  (define document (make-argument 'document document-handle-type))
  (add! 'correct-spelling "Correct Spelling\u2026" "Writes another word in place of the misspelled one at the caret." prose-kind? correct
        (make-argument 'word correction-type #:prompt "What to write" #:default word-to-correct) document)
  (add! 'next-misspelled "Next Misspelled Word" "Selects the next word that the system's dictionary does not have." prose-kind? go-to-next)
  (add! 'learn-spelling "Learn Spelling" "Adds the misspelled word at the caret to the system's dictionary, for other programs too." misspelled-at
        (lambda (ctx) (accept ctx (lambda (m) (run-named-command 'learn-word ctx (misspelled-word m) (misspelled-language m))))))
  (add! 'ignore-spelling "Ignore Spelling" "Takes the misspelled word at the caret for right until Rackmac is closed." misspelled-at
        (lambda (ctx) (accept ctx (lambda (m) (ignore-word! (misspelled-word m))))))
  (register! 'key-binding (key-chord "F7") (invocation-template 'next-misspelled '()))
  (register! 'menu-item 'next-misspelled (menu-item 'next-misspelled 'edit 40 10))
  (register! 'menu-item 'correct-spelling (menu-item 'correct-spelling 'edit 40 20))
  (register! 'menu-item 'context-corrections (menu-item '(choices correct-spelling) 'context 1 10))
  (register! 'menu-item 'context-learn (menu-item '(when-it-applies learn-spelling) 'context 2 10))
  (register! 'menu-item 'context-ignore (menu-item '(when-it-applies ignore-spelling) 'context 2 20)))

(define (add! name title help applies proc . arguments)
  (register! 'command name (make-command name proc #:title title #:help help #:applies (lambda (ctx) (and (applies ctx) #t)) #:arguments arguments)))

;; ---- the marks --------------------------------------------------------------------------------------

(define mark (text-style #:underline 'wavy))     ; in the text's own colour: 'error would make the word red too (rally #519)
(define (marks record)
  (decoration-set (for*/list ([m (in-list (misspellings-of record))] [l (in-list (misspelled-letters m))]) (style-range (car l) (cdr l) mark))))

;; All but those in the word that the caret is at the end of, which may still be being typed: a mark can be on the beginning of it, from a pause.
(define (shown record selection)
  (define all (hash-ref (document-record-derived record) 'spelling #f))
  (define at (and selection (sel-range-empty? (selection-main selection)) (sel-range-from (selection-main selection))))
  (define from (and at (typed-from (document-text (document-record-value record)) at)))
  (define (in-it? d) (and (< (decoration-from d) at) (> (decoration-to d) from)))
  (cond [(not (decoration-set? all)) '()]
        [(and from (ormap in-it? (decorations-in all from at))) (list (decoration-set-filter all (lambda (d) (not (in-it? d)))))]
        [else (list all)]))

;; Where the word starts that ends at this place, or #f when none does.
(define longest-word 60)
(define (typed-from text at)
  (define before (regexp-match #px"(?:\\p{L}|\\p{M}|['\u2019])+$" (rope-ref-string text (max 0 (- at longest-word)) at)))
  (define after (rope-ref-string text at (min (rope-length text) (add1 at))))
  (and before (not (regexp-match? #px"^\\p{L}" after)) (- at (string-length (first before)))))

;; ---- the commands -----------------------------------------------------------------------------------

(define (here ctx) (or (misspelled-at ctx) (error "There is no misspelled word at the caret.")))
;; What to begin with when there are no suggestions to choose from.
(define (word-to-correct ctx) (let ([m (misspelled-at ctx)]) (and m (null? (misspelled-suggestions m)) (misspelled-word m))))

(define (correct ctx word document)
  (define m (here ctx))
  (define now (call-service 'documents 'read document))
  (unless (call-service 'documents 'commit-one document (snapshot-version now)
                        (text-change (snapshot-value now) (edits-for m word)) (hasheq 'label "Correct Spelling"))
    (error "The text cannot be changed here."))
  (void))

;; Only the letters that are others, so that what is said of the rest stays: bold on a part of the word, a link or a comment on all of it. Deleted text between
;; its letters stays too.
(define (edits-for m new)
  (define old (misspelled-word m))
  (define shorter (min (string-length old) (string-length new)))
  (define (same at-old at-new most) (or (for/first ([i (in-range most)] #:unless (char=? (string-ref old (at-old i)) (string-ref new (at-new i)))) i) most))
  (define before (same values values shorter))
  (define after (same (lambda (i) (- (string-length old) i 1)) (lambda (i) (- (string-length new) i 1)) (- shorter before)))
  (define places (append* (for/list ([l (in-list (misspelled-letters m))]) (range (car l) (cdr l)))))
  (define gone (take (drop places before) (- (string-length old) before after)))
  (define put (substring new before (- (string-length new) after)))
  (cond
    ;; a letter that is missing at the start looks like the one after it, and not like what is before the word
    [(and (null? gone) (zero? before)) (define at (first places)) (list (list at (add1 at) (string-append put (substring old 0 1))))]
    [(null? gone) (define at (add1 (list-ref places (sub1 before)))) (list (list at at put))]
    [else (for/list ([p (in-list gone)] [i (in-naturals)]) (list p (add1 p) (if (zero? i) put "")))]))

(define (accept ctx take!)
  (take! (here ctx))
  (derive-again! 'spelling))

;; After what is selected, or from the start again.
(define (go-to-next ctx)
  (define all (misspellings-in ctx))
  (define after (second (or (context-selection ctx) '(0 0))))
  (define next (or (findf (lambda (m) (>= (misspelled-from m) after)) all) (and (pair? all) (first all))))
  (cond [next (run-named-command 'select-range ctx (misspelled-from next) (misspelled-to next))]
        [(spelling-problem) => (lambda (why) (error "Spelling cannot be checked here:" why))]
        [else (error "No misspelled words were found.")]))
