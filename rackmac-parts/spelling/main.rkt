#lang rackmac/part
;; Marks the words that the system's spelling checker does not know, in notes and plain text, and offers others for them.
(require rackmac/documents rackmac/editor rackmac/shell rackmac/spelling rackmac/text racket/list)
(provide start)

(define (start _grants)
  (register! 'setting 'spelling.check
             (make-setting-spec 'spelling.check boolean? #t #:doc "Whether words that may be misspelled are marked." #:scopes '(document kind folder everywhere)))
  (register! 'settings-item 'spelling.check
             (settings-item "Check spelling" "Marks words that the system's dictionary does not have." "Text" 30 'switch))
  (register! 'derived 'spelling (derived marks 400 #:of 'record #:when 'spelling.check) #:doc "The words that may be misspelled.")
  (register! 'selection-decorations 'spelling shown)

  (define document (make-argument 'document document-handle-type))
  (add! 'correct-spelling "Correct Spelling\u2026" "Writes another word in place of the misspelled one at the caret." prose-kind? correct
        (make-argument 'word correction-type #:prompt "What to write" #:default word-to-correct) document)
  (add! 'next-misspelled "Next Misspelled Word" "Selects the next word that the system's dictionary does not have." prose-kind? go-to-next)
  (add! 'learn-spelling "Learn Spelling" "Adds the misspelled word at the caret to the system's dictionary, for other programs too." misspelled-at
        (lambda (ctx) (accept ctx (lambda (word) (run-named-command 'learn-word ctx word)))))
  (add! 'ignore-spelling "Ignore Spelling" "Takes the misspelled word at the caret for right until Rackmac is closed." misspelled-at
        (lambda (ctx) (accept ctx ignore-word!)))
  (register! 'key-binding (key-chord "F7") (invocation-template 'next-misspelled '()))
  (register! 'menu-item 'next-misspelled (menu-item 'next-misspelled 'edit 40 10))
  (register! 'menu-item 'correct-spelling (menu-item 'correct-spelling 'edit 40 20))
  (register! 'menu-item 'context-corrections (menu-item '(choices correct-spelling) 'context 1 10))
  (register! 'menu-item 'context-learn (menu-item '(when-it-applies learn-spelling) 'context 2 10))
  (register! 'menu-item 'context-ignore (menu-item '(when-it-applies ignore-spelling) 'context 2 20)))

(define (add! name title help applies proc . arguments)
  (register! 'command name (make-command name proc #:title title #:help help #:applies (lambda (ctx) (and (applies ctx) #t)) #:arguments arguments)))

;; ---- the marks --------------------------------------------------------------------------------------

(define (marks record)
  (define text (prose-in record))
  (decoration-set (if text (for/list ([m (in-list (misspellings text))]) (style-range (misspelled-from m) (misspelled-to m) 'error)) '())))

;; All but the one that the caret is at the end of: that word may still be being typed.
(define (shown record selection)
  (define all (hash-ref (document-record-derived record) 'spelling #f))
  (define at (and selection (sel-range-empty? (selection-main selection)) (sel-range-from (selection-main selection))))
  (cond [(not (decoration-set? all)) '()]
        [(and at (ormap (lambda (d) (= (decoration-to d) at)) (decorations-in all (max 0 (- at 1)) at)))
         (list (decoration-set-filter all (lambda (d) (not (= (decoration-to d) at)))))]
        [else (list all)]))

;; ---- the commands -----------------------------------------------------------------------------------

(define (word-of ctx m) (rope-ref-string (document-text (context-value ctx)) (misspelled-from m) (misspelled-to m)))
(define (here ctx) (or (misspelled-at ctx) (error "There is no misspelled word at the caret.")))
;; What to begin with when there are no suggestions to choose from.
(define (word-to-correct ctx) (let ([m (misspelled-at ctx)]) (and m (null? (misspelled-suggestions m)) (word-of ctx m))))

(define (correct ctx word document)
  (define m (here ctx))
  (define now (call-service 'documents 'read document))
  (unless (call-service 'documents 'commit-one document (snapshot-version now)
                        (text-change (snapshot-value now) (list (list (misspelled-from m) (misspelled-to m) word))) (hasheq 'label "Correct Spelling"))
    (error "The text cannot be changed here."))
  (void))

(define (accept ctx take!)
  (take! (word-of ctx (here ctx)))
  (derive-again! 'spelling))

;; After what is selected, or from the start again.
(define (go-to-next ctx)
  (define all (misspellings-in ctx))
  (define after (second (or (context-selection ctx) '(0 0))))
  (define next (or (findf (lambda (m) (>= (misspelled-from m) after)) all) (and (pair? all) (first all))))
  (cond [next (run-named-command 'select-range ctx (misspelled-from next) (misspelled-to next))]
        [(spelling-problem) => (lambda (why) (error "Spelling cannot be checked here:" why))]
        [else (error "No misspelled words were found.")]))
