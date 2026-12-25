#lang racket/base
;; A view in a note (rackmac #769): a block of code that is called view shows what it asks for from all notes, as a list, a table or a board
;; (docs/OUTLINE-FORMAT.md, section 14). A click on a row goes to its place, and a task's box ticks it in its note. The note keeps the question alone.
(require racket/contract/base racket/list racket/string
         (only-in "../../rally/rally/main.rkt" button call-soon checkbox column row signal signal-observe! signal-peek signal-set! signal-map signal-view text)
         (only-in "../../rally/rally/draw.rkt" size size-h size-w)
         (only-in "../../rally/rally/element.rkt" constraints constraints-max-w define-element element-children element-data element-type? layout-child! look-properties place-child! properties property
                  set-children! while-attached!)
         (only-in "../../rally/rally/editor.rkt" selection-cursor)
         (prefix-in md: "../../rackmac-markdown/main.rkt") (except-in "../../rackmac-notes/view-query.rkt" row) (prefix-in v: (only-in "../../rackmac-notes/view-query.rkt" row-record row-cells))
         (only-in "../../rackmac-kernel/main.rkt" address document-record-source document-record-value presented workspace-version) (only-in "markdown-chart.rkt" closed-block-of?) (only-in "markdown-parse.rkt" parsed)
         "../date-words.rkt" (only-in "../workspace.rkt" chosen-subject) (only-in "../files.rkt" open-file!) "../link-layer.rkt" "../note-tasks.rkt" "../note-views.rkt" "../workspace.rkt")
(provide (contract-out
          [view-block? (-> any/c boolean?)]
          [view-words (-> string? md:block? string?)]            ; the note's text and the block: what it asks, on one line
          [view-in-text-type element-type?]
          [view-in-text? (-> any/c boolean?)]
          [view-in-text-answer (-> view-in-text? (or/c #f string? answer?))]
          [cell-words (-> any/c string?)]))

(define (view-block? b) (and (md:block? b) (closed-block-of? b "view")))
(define (view-words text b) (string-normalize-spaces (string-join (for/list ([l (in-list (md:code-block-lines b))]) (substring text (first l) (second l))) " ")))

(define (cell-words v) (if (day? v) (day-in-words (value-words v) (today)) (value-words v)))

;; ---- the element ------------------------------------------------------------------------------------

(define (its el key [default #f]) (hash-ref (element-data el) key default))
(define (put! el key v) (hash-set! (element-data el) key v))
(define (view-in-text-answer el) (let ([s (its el 'state)]) (and s (signal-peek s))))

;; query: what it asks. index: which of the note's views it is, from 0.
(define-element view-in-text
  #:properties (append look-properties (properties [query "" measure paint accessibility #:contract string?]
                                                   [index 0 #:contract exact-nonnegative-integer?]))
  #:intrinsic (lambda (_el) (size 560 60))
  #:layout (lambda (el c)
             (unless (its el 'state) (follow! el))
             (define inside (first (element-children el)))
             (define wide (min 900 (constraints-max-w c)))
             (define its-size (layout-child! inside (constraints wide wide 0 100000)))
             (place-child! inside 0 0)
             (size wide (size-h its-size))))

(define (follow! el)
  (define state (signal #f #:equal? eq?))
  (put! el 'state state)
  (set-children! el (list (column #:gap 4 #:padding 6 #:align 'stretch
                                  (row #:gap 8 #:align 'center (text (property el 'query) #:font 'caption #:foreground 'text-2 #:wrap? #t #:grow 1)
                                       (button "Change\u2026" #:name "Change View" #:style-class 'subtle #:action (lambda () (change! el))))
                                  (signal-view state shown))))
  (while-attached! el
    (lambda ()
      (define stop-watching (watch-notes!))
      (define view (view-round el))
      (define this (signal-map (lambda (w) (let* ([r (view-record w view)] [source (and r (document-record-source r))]) (and (path? source) (stem-of-path source)))) workspace-signal))
      (define (ask! _)
        (define records (signal-peek note-records-signal))
        (define query (property el 'query))
        (when records (answer-view! query records (signal-peek this) (lambda (a) (when (equal? query (property el 'query)) (signal-set! state a))))))
      (ask! #f)
      (define stops (list (signal-observe! note-records-signal ask!) (signal-observe! this ask!) stop-watching))
      (lambda () (for ([stop (in-list stops)]) (stop))))))

;; ---- what it shows ----------------------------------------------------------------------------------

(define most-rows 200)
(define (shown a)
  (cond
    [(not a) (text "Looking\u2026" #:foreground 'text-2)]
    [(string? a) (text a #:wrap? #t)]
    [(null? (answer-groups a)) (text "Nothing found" #:foreground 'text-2)]
    [else
     (define-values (groups left-out) (first-rows (answer-groups a)))
     (define hidden (+ left-out (max 0 (- (answer-found a) (length (remove-duplicates (append-map (lambda (g) (map v:row-record (group-rows g))) (answer-groups a)) eq?))))))
     (apply column #:gap 4 #:align 'stretch
            (append (case (answer-layout a) [(board) (list (as-board a groups))] [(table) (as-table a groups)] [else (as-list a groups)])
                    (if (positive? hidden) (list (text (format "\u2026 and ~a more" hidden) #:foreground 'text-2)) '())))]))
(define (first-rows groups)
  (for/fold ([out '()] [room most-rows] [left-out 0] #:result (values (reverse out) left-out)) ([g (in-list groups)])
    (define rows (group-rows g))
    (define n (min room (length rows)))
    (values (if (zero? n) out (cons (group (group-name g) (take rows n)) out)) (- room n) (+ left-out (- (length rows) n)))))

(define (group-title a g)
  (define name (group-name g))
  (format "~a (~a)" (cond [(not name) (format "No ~a" (answer-grouped-by a))] [(string? name) (string-append (string-upcase (substring name 0 (min 1 (string-length name)))) (substring name (min 1 (string-length name))))] [else (cell-words name)])
          (length (group-rows g))))
(define (heading a g) (if (answer-grouped-by a) (list (text (group-title a g) #:style-class 'heading)) '()))

(define (go! source)
  (call-soon
   (lambda ()
     (cond [(pair? source) (define view (open-file! (car source))) (when view (update-view! view #:selection (selection-cursor (cdr source))))]
           [else (run-on-task! 'open-the-task source)]))))
;; The task is what the command is about, as it is in the panel Today.
(define (run-on-task! command task)
  (define w (signal-peek workspace-signal))
  (void (run-from-window! (active-view w) command #:subject (chosen-subject (list (presented task (address 'workspace '(note-view)) (workspace-version w) 'note-task))))))
(define (change! el)
  (define view (view-round el))
  (define record (and view (view-record (signal-peek workspace-signal) view)))
  (define blocks (if record (filter view-block? (md:document-children (parsed (document-record-value record)))) '()))
  (define index (property el 'index))
  (when (< index (length blocks))
    (define at (md:block-start (list-ref blocks index)))
    (call-soon (lambda () (update-view! view #:selection (selection-cursor at)) (run-from-window! view 'change-view)))))
(define (tick! source) (call-soon (lambda () (run-on-task! 'finish-the-task source))))

;; The first column is what is pressed to go there, after the box of a task that is left to do.
(define (first-cell r words #:width [width #f] #:grow [grow 0])
  (define record (v:row-record r))
  (define source (record-source record))
  (define closed? (or (field-true? record "done") (field-true? record "cancelled")))
  (row #:gap 6 #:align 'center #:width width #:grow grow
       (and (eq? (record-kind record) 'task)
            (checkbox "" #:name (string-append "Done: " words) #:checked? closed? #:enabled? (not closed?) #:on-change (lambda (_) (tick! source))))
       (button (if (string=? words "") "\u2013" words) #:style-class 'subtle #:center? #f #:action (lambda () (go! source)))))
(define (field-true? record name) (eq? #t (hash-ref (record-fields record) name #f)))

(define (as-list a groups)
  (append* (for/list ([g (in-list groups)])
             (append (heading a g)
                     (for/list ([r (in-list (group-rows g))])
                       (define words (map cell-words (v:row-cells r)))
                       (define others (filter (lambda (w) (not (string=? w ""))) (rest words)))
                       (row #:gap 8 #:align 'center (first-cell r (first words))
                            (and (pair? others) (text (string-join others "  \u00B7  ") #:foreground 'text-2))))))))

(define cell-width 120)
(define (as-table a groups)
  (define columns (answer-columns a))
  (define (line first-one others) (apply row #:gap 8 #:align 'center first-one (map (lambda (w) (text w #:width cell-width)) others)))
  (define (titled s) (string-append (string-upcase (substring s 0 1)) (substring s 1)))
  (append
   (list (apply row #:gap 8 (text (titled (first columns)) #:style-class 'heading #:grow 1) (map (lambda (c) (text (titled c) #:style-class 'heading #:width cell-width)) (rest columns))))
   (append* (for/list ([g (in-list groups)])
              (append (heading a g)
                      (for/list ([r (in-list (group-rows g))]) (define words (map cell-words (v:row-cells r))) (line (first-cell r (first words) #:grow 1) (rest words))))))
   (if (answer-totals a)
       (list (line (text "Total" #:grow 1 #:style-class 'heading) (map (lambda (t) (if t (value-words t) "")) (rest (answer-totals a)))))
       '())))

(define (as-board a groups)
  (apply row #:gap 12 #:align 'start
         (for/list ([g (in-list groups)])
           (apply column #:gap 4 #:grow 1 #:align 'stretch
                  (append (heading a g)
                          (for/list ([r (in-list (group-rows g))])
                            (define words (map cell-words (v:row-cells r)))
                            (define others (filter (lambda (w) (not (string=? w ""))) (rest words)))
                            (column #:gap 0 #:align 'stretch (first-cell r (first words))
                                    (and (pair? others) (text (string-join others "  \u00B7  ") #:font 'caption #:foreground 'text-2)))))))))
