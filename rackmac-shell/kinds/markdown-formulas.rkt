#lang racket/base
;; Formulas under a note's tables (docs/OUTLINE-FORMAT.md, section 13; rackmac-notes/table-formulas.rkt), kept up to date while the note is edited.
;;
;; Opening a note changes nothing. Once somebody has changed it and pauses, the cells that have formulas are worked out again. That is a change in the
;; background: Undo takes back what the person did, and the cells follow. A part adds functions:
;;
;;   (register! 'formula-function 'net (lambda (gross) (/ gross 1.25)))
(require racket/list racket/string
         (only-in "../../rally/rally/main.rkt" call-after call-soon signal-peek)
         (only-in "../../rally/rally/editor.rkt" decoration-set selection-cursor selection-main sel-range-from style-range text-style)
         "../../rackmac-kernel/main.rkt" (only-in "../../rackmac-kernel/part/documents.rkt" commit-after commit-change commit-document commit-note)
         (only-in "../../rackmac-kernel/part/text.rkt" document-text rope->string text-change)
         (prefix-in md: "../../rackmac-markdown/main.rkt") "../../rackmac-markdown/tables.rkt" "../../rackmac-notes/table-formulas.rkt"
         (only-in "../commands.rkt" edit-document! read-only-document?) (only-in "../date-words.rkt" today) "../derived.rkt" "../entries.rkt" "../menus.rkt" (only-in "../status.rkt") "../workspace.rkt" "markdown-parse.rkt")
(provide formula-function-kind)

(define here (in-kind 'markdown))

(define-registry-kind formula-function
  #:key symbol? #:value procedure? #:access '(documents read)
  #:doc "A function for the formulas under a note's tables: it is given numbers, texts and booleans, and gives one of them.")
(define (functions) (registry-entries 'formula-function))
(define ((function-named entries) name)
  (define e (findf (lambda (e) (string-ci=? (symbol->string (entry-key e)) name)) entries))
  (and e (entry-value e)))

(define (has-formula? value) (regexp-match? #px"(?m:^ {0,3}(?:`{3,}|~{3,})\\s*(?i:formula))" (rope->string (document-text value))))
(define (edits-of value function)
  (define-values (edits _problems) (formula-results (parsed value) #:today (today) #:function function))
  (for/list ([e (in-list edits)]) (list (md:edit-start e) (md:edit-end e) (md:edit-text e))))

;; ---- working out again ------------------------------------------------------------------------------

(define pause 500)
(define wanted (hasheqv))       ; document's number -> what its last change asked with. Only Rally's interface thread uses it
(define (changed! c)
  (when (and (commit-change c) (commit-after c) (not (hash-ref (commit-note c) 'formulas? #f)))
    (define number (commit-document c))
    (call-soon
     (lambda ()
       (define ask (box #f))
       (set! wanted (hash-set wanted number ask))
       (void (call-after pause (lambda ()
                                 (when (eq? ask (hash-ref wanted number #f))
                                   (set! wanted (hash-remove wanted number))
                                   (work-out-again! number)))))))))
(void (register! 'change-listener 'note-formulas changed! #:scope here))

(define (work-out-again! number)
  (define record (workspace-document (signal-peek workspace-signal) number))
  (when (and record (not (read-only-document? record)) (has-formula? (document-record-value record)))
    (define entries (functions))
    (void
     ;; a part's function runs under that part's custodian, which a parallel thread must not (#935)
     (spawn-task #:name 'note-formulas #:parallel? (null? entries)
                 (lambda (_w)
                   (define value (document-record-value record))
                   (define edits (edits-of value (function-named entries)))
                   (define now (workspace-document (signal-peek workspace-signal) number))
                   ;; what was changed meanwhile asks again
                   (when (and (pair? edits) now (eqv? (document-record-version now) (document-record-version record)))
                     (call-service 'documents 'commit-one number (document-record-version record) (text-change value edits)
                                   (hasheq 'label "Formulas" 'purpose 'background 'formulas? #t))))))))

;; ---- what is wrong ----------------------------------------------------------------------------------

;; (listof problem), and whether the cells are not what they come to. No function of a part is called for it.
(struct state (problems old?) #:transparent)
(define (state-of value)
  (cond
    [(has-formula? value)
     (define named (function-named (functions)))
     (define-values (edits problems) (formula-results (parsed value) #:today (today) #:function (lambda (name) (and (named name) 'later))))
     (state problems (pair? edits))]
    [else #f]))
(void (register! 'derived 'note-formulas (derived state-of 1200) #:scope here #:doc "What is wrong with the formulas of a note."))
(define (state-now record) (let ([s (hash-ref (document-record-derived record) 'note-formulas #f)]) (and (state? s) s)))

(define mark (text-style #:underline 'wavy))
(void
 (register! 'text-decorations 'note-formulas
            (lambda (record)
              (define s (state-now record))
              (define end (string-length (rope->string (document-text (document-record-value record)))))
              (define its (if s (filter (lambda (p) (< (problem-from p) (min end (problem-to p)))) (state-problems s)) '()))
              (if (null? its) '() (list (decoration-set (for/list ([p (in-list its)]) (style-range (problem-from p) (min end (problem-to p)) mark))))))
            #:scope here)
 (register! 'status-segment 'note-formulas
            (status-segment (lambda (ctx)
                              (define s (and (context-record ctx) (state-now (context-record ctx))))
                              (cond [(not s) #f]
                                    [(pair? (state-problems s)) (problem-words (first (state-problems s)))]
                                    [(state-old? s) "Formulas are not up to date"]
                                    [else #f]))
                            'work-out-formulas 25)
            #:scope here))

;; ---- the commands -----------------------------------------------------------------------------------

(define (in-note? ctx)
  (define record (context-record ctx))
  (and (context-view ctx) record (eq? (document-record-kind record) 'markdown) (not (read-only-document? record))))
(define (caret ctx)
  (define its (view-of (context-workspace ctx) (context-view ctx)))
  (sel-range-from (selection-main (or (view-state-selection its) (selection-cursor 0)))))
(define-syntax-rule (define-formula-command (name argument ...) order title help body)
  (begin
    (define-command (name argument ...) #:title title #:help help #:applies in-note? #:scope here body)
    (void (register! 'menu-item 'name (menu-item 'name 'note-table 15 order) #:scope here))))

;; The table that the caret is in, or whose formulas it is in, and those formulas' block or #f.
(define (table-and-block ctx)
  (define at (caret ctx))
  (define blocks (md:document-children (parsed (context-value ctx))))
  (define (in? b) (<= (md:block-start b) at (md:block-end b)))
  (define t (or (for/or ([b (in-list blocks)]) (and (in? b) (if (md:table? b) b (and (formula-block? b) (table-above blocks b)))))
                (raise-user-error "Put the caret in the table that the formula is for.")))
  (values t (findf (lambda (b) (and (formula-block? b) (eq? t (table-above blocks b)))) blocks)))
(define (line-break ctx)
  (if (regexp-match? #rx"\r\n" (rope->string (document-text (context-value ctx)))) "\r\n" "\n"))
;; Edits that put this line at the end of the table's formulas, or below it as the first.
(define (formula-added ctx line)
  (define-values (t b) (table-and-block ctx))
  (define break (line-break ctx))
  (cond
    [b (define last-fence (last (filter (lambda (k) (eq? (md:token-role k) 'fence)) (md:block-tokens b))))
       (define at (md:token-start last-fence))
       (list (list at at (string-append line break)))]
    [else
     (define end (md:block-end t))
     (list (list end end (string-append break break "```formula" break line break "```" break)))]))
(define-formula-command (insert-formula [formula string-type #:prompt "Formula, such as Amount = Hours * Rate"])
  10 "Insert &Formula\u2026" "Works out cells of the table here: Amount = Hours * Rate for a column, Total row = sum for a row."
  (let ([line (string-normalize-spaces formula)])
    (unless (regexp-match? #rx"=" line) (raise-user-error "A formula is written as Column = what it comes to."))
    (edit-document! ctx (formula-added ctx line) #:label "Insert Formula")))

(define-formula-command (table-total)
  20 "Add T&otal Row" "Puts a row at the end of the table that adds up its columns of numbers."
  (let ()
    (define-values (t _b) (table-and-block ctx))
    (define grid (table-grid t))
    (when (for/or ([row (in-list (rest grid))]) (string-ci=? "total" (string-trim (first row) #px"[\\s*]+"))) (raise-user-error "The table has a row named Total."))
    (define new (append grid (list (cons "Total" (map (lambda (_) "") (rest (first grid)))))))
    (define row (for/list ([e (in-list (table-grid-edits (parsed (context-value ctx)) t new))]) (list (md:edit-start e) (md:edit-end e) (md:edit-text e))))
    (define formula (formula-added ctx "Total row = sum"))
    ;; both may be at the table's end, and are one text there
    (define-values (same others) (partition (lambda (e) (= (first e) (second e) (first (first formula)))) row))
    (define f (first formula))
    (edit-document! ctx (sort (cons (list (first f) (second f) (string-append* (append (map third same) (list (third f))))) others) < #:key first) #:label "Add Total Row")))

(define-formula-command (work-out-formulas)
  30 "&Work Out Formulas" "Brings the cells that have formulas up to date. That happens by itself while a note is changed."
  (let ()
    (define-values (edits problems) (formula-results (parsed (context-value ctx)) #:today (today) #:function (function-named (functions))))
    (cond [(pair? edits) (edit-document! ctx (for/list ([e (in-list edits)]) (list (md:edit-start e) (md:edit-end e) (md:edit-text e))) #:label "Work Out Formulas")]
          [(pair? problems) (raise-user-error (problem-words (first problems)))]
          [else (void)])))
