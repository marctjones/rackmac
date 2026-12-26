#lang rackmac/part
(provide add-markdown-formulas!)
;; Formulas under a note's tables (docs/OUTLINE-FORMAT.md, section 13; rackmac-notes/table-formulas.rkt), kept up to date while the note is edited.
;;
;; Opening a note changes nothing. Once somebody has changed it and pauses, the cells that have formulas are worked out again. That is a change in the
;; background: Undo takes back what the person did, and the cells follow. A part adds functions (formula-functions.rkt).
(require racket/list racket/string rackmac/documents rackmac/editor rackmac/elements rackmac/shell rackmac/text
         (prefix-in md: rackmac/markdown)
         (only-in rackmac/markdown formula-results formula-block? table-above table-grid table-grid-edits
                  problem-from problem-to problem-words)
         "markdown-parse.rkt" "note.rkt")

(define here (in-kind 'markdown))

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
(define (work-out-again! number)
  (define record (workspace-document (signal-peek workspace-signal) number))
  (when (and record (not (read-only-document? record)) (has-formula? (document-record-value record)))
    (define entries (formula-functions))
    (void
     ;; a part's function runs under that part's custodian, which a parallel thread must not (#935)
     (start-work
      (lambda ()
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
     (define named (function-named (formula-functions)))
     (define-values (edits problems) (formula-results (parsed value) #:today (today) #:function (lambda (name) (and (named name) 'later))))
     (state problems (pair? edits))]
    [else #f]))
(define (add-markdown-formulas!)
(void (register! 'change-listener 'note-formulas changed! #:scope here))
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
  (define its (view-of (signal-peek workspace-signal) (context-view ctx)))
  (sel-range-from (selection-main (or (view-state-selection its) (selection-cursor 0)))))
(define-syntax-rule (define-formula-command (name argument ...) order title help body)
  (begin
    (define (name ctx argument ...)
  body)
(register! 'command 'name
           (make-command 'name name #:title title #:help help
                         #:applies in-note? #:arguments '() #:repeatable? #t)
           #:scope here #:doc help)
    (void (register! 'menu-item 'name (menu-item 'name 'note-table 15 order) #:scope here))))

;; The table that the caret is in, or whose formulas it is in, and those formulas' block or #f.
(define (table-and-block ctx)
  (define at (caret ctx))
  (define blocks (md:document-children (parsed (context-value ctx))))
  (define (in? b) (<= (md:block-start b) at (md:block-end b)))
  (define t (or (for/or ([b (in-list blocks)]) (and (in? b) (if (md:table? b) b (and (formula-block? b) (table-above blocks b)))))
                (error "Put the caret in the table that the formula is for.")))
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
(define (insert-formula ctx formula)
  (let ([line (string-normalize-spaces formula)])
    (unless (regexp-match? #rx"=" line) (error "A formula is written as Column = what it comes to."))
    (edit-note! ctx (formula-added ctx line) #:label "Insert Formula")))
(register! 'command 'insert-formula
           (make-command 'insert-formula insert-formula #:title "Insert &Formula\u2026" #:help "Works out cells of the table here: Amount = Hours * Rate for a column, Total row = sum for a row."
                         #:applies in-note? #:arguments (list (make-argument 'formula string-type #:prompt "Formula, such as Amount = Hours * Rate")) #:repeatable? #t)
           #:scope here #:doc "Works out cells of the table here: Amount = Hours * Rate for a column, Total row = sum for a row.")
(void (register! 'menu-item 'insert-formula (menu-item 'insert-formula 'note-table 15 10) #:scope here))

(define-formula-command (table-total)
  20 "Add T&otal Row" "Puts a row at the end of the table that adds up its columns of numbers."
  (let ()
    (define-values (t _b) (table-and-block ctx))
    (define grid (table-grid t))
    (when (for/or ([row (in-list (rest grid))]) (string-ci=? "total" (string-trim (first row) #px"[\\s*]+"))) (error "The table has a row named Total."))
    (define new (append grid (list (cons "Total" (map (lambda (_) "") (rest (first grid)))))))
    (define row (for/list ([e (in-list (table-grid-edits (parsed (context-value ctx)) t new))]) (list (md:edit-start e) (md:edit-end e) (md:edit-text e))))
    (define formula (formula-added ctx "Total row = sum"))
    ;; both may be at the table's end, and are one text there
    (define-values (same others) (partition (lambda (e) (= (first e) (second e) (first (first formula)))) row))
    (define f (first formula))
    (edit-note! ctx (sort (cons (list (first f) (second f) (string-append* (append (map third same) (list (third f))))) others) < #:key first) #:label "Add Total Row")))

(define-formula-command (work-out-formulas)
  30 "&Work Out Formulas" "Brings the cells that have formulas up to date. That happens by itself while a note is changed."
  (let ()
    (define-values (edits problems) (formula-results (parsed (context-value ctx)) #:today (today) #:function (function-named (formula-functions))))
    (cond [(pair? edits) (edit-note! ctx (for/list ([e (in-list edits)]) (list (md:edit-start e) (md:edit-end e) (md:edit-text e))) #:label "Work Out Formulas")]
          [(pair? problems) (error (problem-words (first problems)))]
          [else (void)])))
(void))
