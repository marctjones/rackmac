#lang rackmac/part
;; Formulas under a note's tables (docs/OUTLINE-FORMAT.md, section 13), kept up to date while the note is edited. rackmac/markdown works them out.
;;
;; Opening a note changes nothing. Once somebody has changed it and pauses, the cells that have formulas are worked out again. That is a change in the
;; background: Undo takes back what the person did, and the cells follow. A part adds functions, each an entry of the kind `formula-function`.
(require racket/list racket/string rackmac/documents rackmac/editor rackmac/elements rackmac/markdown rackmac/shell rackmac/text "editing.rkt")
(provide add-formulas!)

;; ---- working out again ------------------------------------------------------------------------------

(define pause 500)                ; milliseconds
(define due (make-hasheqv))       ; document's number -> when that long has passed since its last change
(define worker #f)                ; what start-work gave, while there is a thread that waits for them. One for all: a part has few
(define (changed! c)
  (when (and (commit-change c) (commit-after c) (not (hash-ref (commit-note c) 'formulas? #f)))
    (hash-set! due (commit-document c) (+ (current-inexact-monotonic-milliseconds) pause))
    (unless (and worker (not (sync/timeout 0 worker))) (set! worker (start-work wait-and-work)))))      ; Stop may have ended it
(define (wait-and-work)
  (define all (hash->list due))
  (cond
    [(null? all) (set! worker #f)
                 (unless (hash-empty? due) (wait-and-work))]      ; a change that still saw this thread
    [else
     (define next (first (sort all < #:key cdr)))
     (define left (- (cdr next) (current-inexact-monotonic-milliseconds)))
     (cond [(positive? left) (sleep (/ left 1000.0))]
           [else (hash-remove! due (car next))                    ; first: what is changed from now on asks again
                 (when (document-to-change? (car next))
                   (with-handlers ([exn:fail? (lambda (e) (log-warning "formulas were not worked out: ~a" (exn-message e)))])      ; such as of a note that was just closed
                     (work-out-again! (car next))))])
     (wait-and-work)]))
(define (work-out-again! number)
  (define s (call-service 'documents 'read number))
  (when (has-formula? (snapshot-value s))
    (define-values (edits _problems) (note-formulas (snapshot-value s)))
    ;; what was changed meanwhile asks again
    (when (and (pair? edits) (= (snapshot-version s) (snapshot-version (call-service 'documents 'read number))))
      (call-service 'documents 'commit-one number (snapshot-version s) (text-change (snapshot-value s) (map as-list edits))
                    (hasheq 'label "Formulas" 'purpose 'background 'formulas? #t)))))

;; ---- what is wrong ----------------------------------------------------------------------------------

;; Its problems, and whether the cells are not what they come to. No function of a part is called for it.
(struct state (problems old?))
(define (state-of value)
  (and (has-formula? value)
       (let-values ([(edits problems) (note-formulas value #f)]) (state problems (pair? edits)))))
(define (state-in derived) (and (state? derived) derived))

(define mark (text-style #:underline 'wavy))
(define (marks record)
  (define s (state-in (hash-ref (document-record-derived record) 'note-formulas #f)))
  (define end (rope-length (document-text (document-record-value record))))
  (define its (if s (filter (lambda (p) (< (formula-problem-from p) (min end (formula-problem-to p)))) (state-problems s)) '()))
  (if (null? its) '() (list (decoration-set (for/list ([p (in-list its)]) (style-range (formula-problem-from p) (min end (formula-problem-to p)) mark))))))
(define (in-status ctx)
  (define s (state-in (context-derived ctx 'note-formulas)))
  (cond [(not s) #f]
        [(pair? (state-problems s)) (formula-problem-words (first (state-problems s)))]
        [(state-old? s) "Formulas are not up to date"]
        [else #f]))

;; ---- the commands -----------------------------------------------------------------------------------

;; The table that the caret is in, or whose formulas it is in, and those formulas' block or #f.
(define (table-and-block ctx)
  (define at (caret-in ctx))
  (define blocks (md:document-children (tree-in ctx)))
  (define (in? b) (<= (md:block-start b) at (md:block-end b)))
  (define t (or (for/or ([b (in-list blocks)]) (and (in? b) (if (md:table? b) b (and (formula-block? b) (table-of-formulas blocks b)))))
                (error "Put the caret in the table that the formula is for.")))
  (values t (findf (lambda (b) (and (formula-block? b) (eq? t (table-of-formulas blocks b)))) blocks)))
;; The edit that puts this line at the end of the table's formulas, or below it as the first.
(define (formula-added ctx line)
  (define-values (t b) (table-and-block ctx))
  (define break (line-break-in (string-in ctx)))
  (define at (if b (md:token-start (last (filter (lambda (k) (eq? (md:token-role k) 'fence)) (md:block-tokens b)))) (md:block-end t)))
  (list at at (if b (string-append line break) (string-append break break "```formula" break line break "```" break))))

(define (insert-formula ctx formula)
  (unless (regexp-match? #rx"=" formula) (error "A formula is written as Column = what it comes to."))
  (change! ctx (list (formula-added ctx (string-normalize-spaces formula))) #:label "Insert Formula"))
(define (add-total-row ctx)
  (define-values (t _b) (table-and-block ctx))
  (define grid (table-grid t))
  (when (for/or ([row (in-list (rest grid))]) (string-ci=? "total" (string-trim (first row) #px"[\\s*]+"))) (error "The table has a row named Total."))
  (define new (append grid (list (cons "Total" (map (lambda (_) "") (rest (first grid)))))))
  (define row (map as-list (table-grid-edits (tree-in ctx) t new)))
  (define f (formula-added ctx "Total row = sum"))
  ;; both may be at the table's end, and are one text there
  (define-values (same others) (partition (lambda (e) (= (first e) (second e) (first f))) row))
  (change! ctx (sort (cons (list (first f) (second f) (string-append* (append (map third same) (list (third f))))) others) < #:key first) #:label "Add Total Row"))
(define (work-out-now ctx)
  (define-values (edits problems) (note-formulas (context-value ctx)))
  (cond [(pair? edits) (change! ctx edits #:label "Work Out Formulas")]
        [(pair? problems) (error (formula-problem-words (first problems)))]
        [else (void)]))

(define (add-formulas!)
  (register! 'change-listener 'note-formulas changed! #:scope here)
  (register! 'derived 'note-formulas (derived state-of 1200) #:scope here #:doc "What is wrong with the formulas of a note.")
  (register! 'text-decorations 'note-formulas marks #:scope here)
  (add-command! 'insert-formula "Insert &Formula\u2026" "Works out cells of the table here: Amount = Hours * Rate for a column, Total row = sum for a row." insert-formula
                #:in '(note-table 15 10) #:arguments (list (make-argument 'formula string-type #:prompt "Formula, such as Amount = Hours * Rate")))
  (add-command! 'table-total "Add T&otal Row" "Puts a row at the end of the table that adds up its columns of numbers." add-total-row #:in '(note-table 15 20))
  (add-command! 'work-out-formulas "&Work Out Formulas" "Brings the cells that have formulas up to date. That happens by itself while a note is changed." work-out-now #:in '(note-table 15 30))
  (register! 'status-segment 'note-formulas (status-segment in-status 'work-out-formulas 25) #:scope here))
