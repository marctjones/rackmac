#lang rackmac/part
;; Tracked changes in the Review menu: turned on and off, and accepted or rejected, one by one or all. They also work on a change in the panel
;; Comments, by a right click there. With none given it is the one that the caret is in, or all that is selected.
(require racket/list rackmac/docx rackmac/shell rackmac/text "file.rkt" "format.rkt" "paragraphs.rkt" "table-changes.rkt" "tracked.rkt" "typing.rkt")
(provide add-change-commands!)

(define (add-change-commands! here)
  (define (add! name title help run order #:keys [keys #f] #:arguments [arguments '()] #:menu [menu 'wordprocessor-review])
    (add-command! here name title help run keys 20 order #:menu menu #:arguments arguments))
  (define note (make-argument 'note margin-note-type #:from-subject? #t #:optional? #t))
  (add! 'wordprocessor-track-changes "&Track Changes" "Shows what is typed, deleted and formatted from now on as changes, or no longer." track! 10 #:keys "Mod+Shift+E")
  (add! 'wordprocessor-accept "&Accept Change" "Makes the change here final." (one #t "Accept Change") 20 #:arguments (list note))
  (add! 'wordprocessor-reject "Re&ject Change" "Takes the change here back." (one #f "Reject Change") 30 #:arguments (list note))
  (add! 'wordprocessor-accept-all "Accept A&ll Changes" "Makes every change in the document final." (all #t "Accept All Changes") 40)
  (add! 'wordprocessor-reject-all "Reject All Cha&nges" "Takes every change in the document back." (all #f "Reject All Changes") 50)
  (add! 'wordprocessor-next-change "Ne&xt Change" "Goes to the next tracked change." (go-to-change #t) 60)
  (add! 'wordprocessor-previous-change "&Previous Change" "Goes to the tracked change before this one." (go-to-change #f) 70)
  (add! 'wordprocessor-remove-restriction "Remove Restri&ction\u2026" "Opens a copy that can be changed freely, when the author allows only reading, comments, tracked changes or filling in a form. The document itself stays as it is." remove-restriction! 80 #:menu #f)
  (register! 'command 'wordprocessor-remove-restriction-with
             (make-command 'wordprocessor-remove-restriction-with remove-restriction-with! #:title "Remove Restriction with Password\u2026" #:repeatable? #f
                           #:help "Opens a copy without what its author restricted with a password. The document itself stays as it is."
                           #:arguments (list (make-argument 'password string-type #:prompt "The password of the restriction")))
             #:scope here)
  (register! 'status-segment 'wordprocessor-tracking
             (status-segment (lambda (ctx) (and (document? (context-value ctx)) (tracking? (context-value ctx)) "Tracking Changes")) 'wordprocessor-track-changes 25) #:scope here))

(define (size document) (rope-length (document-text document)))

(define (track! ctx)
  (define document (context-value ctx))
  (define n (size document))
  (unforced! document)
  (unless (for/or ([p (in-list (property-set->list (document-properties document)))]) (eq? (third p) 'word-paragraph)) (error "This document cannot be changed here."))
  (if (tracking? document)
      (commit-always! ctx "Stop Tracking" (text-change document '() #:remove (list (list 0 n 'word-tracking))))
      (commit-always! ctx "Track Changes" (text-change document '() #:set (list (list 0 n 'word-tracking #t))))))


;; Where each change begins that can be answered by itself, in order. One that stands in pieces, as words that had looked different do, is one.
(define (change-places document)
  (define all (sort (changes-in document 0 (size document)) < #:key first))
  (define (name p at) (list at (third p) (take (fourth p) 2)))
  (define ends (for/hash ([p (in-list all)]) (values (name p (second p)) #t)))
  (remove-duplicates (for/list ([p (in-list all)] #:unless (hash-ref ends (name p (first p)) #f)) (first p))))
(define ((go-to-change forward?) ctx)
  (define places (change-places (context-value ctx)))
  (define at (first (context-selection ctx)))
  (when (null? places) (error "There are no tracked changes in this document."))
  (define place (if forward? (or (findf (lambda (p) (> p at)) places) (first places)) (or (findf (lambda (p) (< p at)) (reverse places)) (last places))))
  (go-to! ctx "Change" place))

;; ---- which change ---------------------------------------------------------------------------------------

(define (changes-in document from to [keys '(inserted deleted word-was word-paragraph-was cell-inserted cell-deleted)])
  (filter (lambda (p) (memq (third p) keys)) (property-set-in (document-properties document) from to)))
;; The row that a place is in, when that is inserted or deleted as a whole.
(define (changed-row document at)
  (define t (and (< at (size document)) (text-table-at document at)))
  (and t (for/first ([r (in-list (text-table-rows t))]
                     #:when (and (<= (text-table-row-from r) at (sub1 (text-table-row-to r)))
                                 (or (hash-ref (text-table-row-properties r) 'inserted #f) (hash-ref (text-table-row-properties r) 'deleted #f))))
           r)))

;; The break of the cell that a place is in, when the column of that is inserted or deleted as a whole.
(define (changed-column document at)
  (define t (and (< at (size document)) (text-table-at document at)))
  (for*/first ([column (in-list (if t (tracked-columns t) '()))] [cell (in-list (third column))] #:when (<= (text-table-cell-from cell) at (text-table-cell-break cell)))
    (text-table-cell-break cell)))

(define ((one accept? label) ctx note)
  (define document (context-value ctx))
  (define-values (from to) (let ([s (context-selection ctx)]) (if note (values (margin-note-position note) (margin-note-position note)) (values (first s) (second s)))))
  (define (resolve! from to [what 'all]) (answer! ctx label from to accept? what))
  (cond
    [(< from to) (if (null? (changes-in document from to)) (error "There is no tracked change here.") (resolve! from to))]
    [else
     (define near (changes-in document (max 0 (sub1 from)) (min (size document) (add1 from))))
     (define row (and (or (not note) (eq? (hash-ref (property-set-at (document-properties document) from) 'ends #f) 'row)) (changed-row document from)))
     (define column (and (not row) (or (not note) (regexp-match? #rx"column: " (margin-note-title note))) (changed-column document from)))
     (define end (paragraph-end document from))
     (define (goes-on? p) (<= (first p) from (sub1 (second p))))
     (define (of-letters? p) (memq (third p) '(inserted deleted word-was)))
     ;; the one that goes on after the caret before the one that ends at it, and that of the paragraph last. The panel gives the very place.
     (define here
       (cond [row (list (text-table-row-from row) (text-table-row-to row))]
             [column (list column (add1 column))]
             [note (findf goes-on? near)]
             [else (or (findf (lambda (p) (and (of-letters? p) (goes-on? p))) near) (findf (lambda (p) (and (of-letters? p) (= (second p) from))) near)
                       (and end (hash-ref (property-set-at (document-properties document) end) 'word-paragraph-was #f) (list end (add1 end))))]))
     (cond [(not here) (error "There is no tracked change here.")]
           [(eq? (third* here) 'word-was) (let ([whole (whole-formatting document here)]) (resolve! (car whole) (cdr whole)))]
           ;; the break of a cell can have a change of its paragraph beside that of the column
           [else (resolve! (first here) (second here) (cond [column 'columns] [row 'all] [else 'no-columns]))])]))
(define (third* here) (and (pair? (cddr here)) (third here)))
;; One change of formatting stands in pieces where the words looked different before, and is answered as one, as the panel shows it.
(define (whole-formatting document here)
  (define pieces (filter (lambda (p) (equal? (take (fourth p) 2) (take (fourth here) 2))) (changes-in document 0 (size document) '(word-was))))
  (let grow ([from (first here)] [to (second here)])
    (define before (findf (lambda (p) (= (second p) from)) pieces))
    (define after (findf (lambda (p) (= (first p) to)) pieces))
    (if (or before after) (grow (if before (first before) from) (if after (second after) to)) (cons from to))))

;; All are answered in the file, since the text does not have them all: some are in headers, footers, notes and text boxes, or on what shows no words.
(define ((all accept? label) ctx)
  (define document (context-value ctx))
  (unforced! document)
  (define-values (new left?) (all-answered document accept?))
  (put-in-place! ctx label new)
  (when left? (say-changes-left!)))

;; What is changed inside a field, such as the number that a reference shows, is answered in the file, since no part of a field can be changed in the text.
(define (answer! ctx label from to accept? [what 'all])
  (define document (context-value ctx))
  (unforced! document)
  (define fields (ranges-in document from to '(word-field)))
  (define inside
    (sort (remove-duplicates
           (for*/list ([p (in-list (changes-in document from to '(inserted deleted word-was)))] [f (in-list fields)]
                       #:when (and (< (first p) (second f)) (< (first f) (second p)) (or (< (first f) (first p)) (< (second p) (second f)))
                                   (changeable? document (paragraph-end document (first f)))))
             (cons (max (first p) (first f)) (min (second p) (second f)))))
          < #:key car))
  (define new (if (null? inside) document (remade document (lambda (bytes) (changes-answered bytes inside accept?)))))
  (define change (resolved new from (max from (+ to (- (size new) (size document)))) accept? what))
  (cond [(and (not change) (null? inside)) (error "That part of the document cannot be changed here.")]
        [(null? inside) (commit-always! ctx label change)]
        [change (let-values ([(after _inverse) (change-apply change new)]) (put-in-place! ctx label after))]
        [else (put-in-place! ctx label new)]))

;; ---- accepted and rejected --------------------------------------------------------------------------------

;; The change that makes those of from..to final or takes them back, or #f when none of them can be. what: 'all, 'columns for nothing but the columns of
;; tables, or 'no-columns.
(define (resolved document from to accept? what)
  (define properties (document-properties document))
  (define (goes? said) (hash-has-key? said (if accept? 'deleted 'inserted)))
  (define its (if (eq? what 'columns) '() (changes-in document from to '(inserted deleted))))
  (define edges (sort (remove-duplicates (append (list from to) (filter (lambda (at) (< from at to)) (append (map first its) (map second its))))) <))
  (define-values (rows-gone rows-kept row-removals row-sets) (if (eq? what 'columns) (values '() '() '() '()) (rows-in document from to goes?)))
  (define-values (cells-gone column-removals column-sets) (if (eq? what 'no-columns) (values '() '() '()) (columns-in document from to accept?)))
  (define parts-gone (outermost (append rows-gone (joined cells-gone))))
  ;; (cons from to) each: what goes, and what stays and is a change no longer
  (define-values (gone plain)
    (for*/fold ([gone parts-gone] [plain rows-kept] #:result (values (sort gone < #:key car) plain))
               ([part (in-list (map cons (drop-right edges 1) (rest edges)))]
                [said (in-value (property-set-at properties (car part)))]
                #:when (or (hash-has-key? said 'inserted) (hash-has-key? said 'deleted))
                [stretch (in-list (whole-stretches document (car part) (cdr part)))]
                [s (in-list (outside (car stretch) (cdr stretch) parts-gone))])
      (cond [(goes? said)
             (define deleted (deletable document (car s) (cdr s)))
             ;; a break that must stay, such as a cell's last one, is an ordinary one from then on
             (values (append deleted gone) (append (outside (car s) (cdr s) deleted) plain))]
            [else (values gone (cons s plain))])))
  (define edits (for/list ([g (in-list gone)]) (list (car g) (cdr g) "")))
  (define-values (sets removals) (if (eq? what 'columns) (values '() '()) (formatting-resolved document from to accept?)))
  ;; a setting or removal in the text that the edits give, without what is gone
  (define (moved what)
    (for*/list ([w (in-list what)] [left (in-list (outside (first w) (second w) gone))])
      (define at (moved-place edits (car left)))
      (list* at (+ at (- (cdr left) (car left))) (cddr w))))
  (and (or (pair? gone) (pair? plain) (pair? removals) (pair? column-removals))
       (text-change document edits
                    #:set (moved (append column-sets row-sets sets))
                    #:remove (moved (append (for*/list ([p (in-list plain)] [key (in-list '(inserted deleted word-moved))]) (list (car p) (cdr p) key)) column-removals row-removals removals)))))

;; Those that are in no other one of them.
(define (outermost parts)
  (define all (remove-duplicates parts))
  (filter (lambda (p) (not (for/or ([o (in-list all)]) (and (not (equal? o p)) (<= (car o) (car p)) (<= (cdr p) (cdr o)))))) all))

;; The columns of tables that are inserted or deleted and have a cell in from..to: the cells that go, (cons from to) each; what is said no longer of those that
;; stay, (list from to key); and what the tables' own breaks say then, (list from to key value).
(define (columns-in document from to accept?)
  (define tables
    (remove-duplicates (for*/list ([p (in-list (changes-in document from to '(cell-inserted cell-deleted)))] [t (in-value (text-table-at document (max from (first p))))] #:when t) t)
                       #:key text-table-from))
  (for/fold ([gone '()] [removals '()] [sets '()]) ([t (in-list tables)])
    (define its (filter (lambda (column) (for/or ([cell (in-list (third column))]) (<= from (text-table-cell-break cell) (sub1 to)))) (tracked-columns t)))
    (define-values (going staying) (partition (lambda (column) (eq? (second column) (if accept? 'cell-deleted 'cell-inserted))) its))
    (values (append (if (= (length going) (text-table-column-count t))
                        (list (cons (text-table-from t) (text-table-to t)))
                        (for*/list ([column (in-list going)] [cell (in-list (third column))]) (cons (text-table-cell-from cell) (add1 (text-table-cell-break cell)))))
                    gone)
            (append (for*/list ([column (in-list staying)] [cell (in-list (third column))] [r (in-list (no-longer document cell (second column)))]) r) removals)
            (append (if (memv (length going) (list 0 (text-table-column-count t))) '() (for/list ([m (in-list (columns-left t (map first going) (not accept?)))]) (list (first m) (add1 (first m)) (second m) (third m)))) sets))))
;; With a column that stays after all, the words that the same person deleted with it.
(define (no-longer document cell key)
  (define at (text-table-cell-break cell))
  (define who (first (hash-ref (text-table-cell-properties cell) key)))
  (cons (list at (add1 at) key)
        (if (eq? key 'cell-deleted)
            (for/list ([p (in-list (changes-in document (text-table-cell-from cell) at '(deleted)))] #:when (equal? (first (fourth p)) who))
              (list (max (first p) (text-table-cell-from cell)) (min (second p) at) 'deleted))
            '())))

;; What makes the changed formatting in from..to final, or puts back what was there before: settings and removals.
(define (formatting-resolved document from to accept?)
  (define properties (document-properties document))
  (define its
    (for*/list ([p (in-list (changes-in document from to '(word-was)))]
                [s (in-list (whole-stretches document (max from (first p)) (min to (second p))))])
      (list (car s) (cdr s) (third (fourth p)))))
  (define ends
    (for*/list ([p (in-list (changes-in document from to '(word-paragraph-was)))] [at (in-range (max from (first p)) (min to (second p)))] #:when (changeable? document at)) at))
  (define answered (for*/list ([s (in-list its)] [key (in-list '(word-was word-restored))]) (list (first s) (second s) key)))
  (cond
    [accept? (values '() (append answered (for*/list ([end (in-list ends)] [key (in-list '(word-paragraph-was word-paragraph-restored))]) (list end (add1 end) key))))]
    [else
     (define (kept key) (for/list ([s (in-list its)] #:when (assq key (third s))) (cons (first s) (second s))))
     (define-values (sets removals of-styles)
       (for/fold ([sets '()] [removals '()] [of-styles '()]) ([end (in-list ends)])
         (define-values (s r of-style) (paragraph-back document end kept))
         (values (append s sets) (append r removals) (cons (cons end of-style) of-styles))))
     ;; what the letters had from a style that their paragraph has no longer is what they have from the one it gets back
     (define (value at key old) (let ([p (assv (paragraph-end document at) of-styles)]) (if p ((cdr p) key old) old)))
     (for*/fold ([sets (append (for/list ([s (in-list its)]) (list (first s) (second s) 'word-restored #t)) sets)]
                 [removals (append (for/list ([s (in-list its)]) (list (first s) (second s) 'word-was)) removals)])
                ([s (in-list its)] [old (in-list (third s))] [line (in-list (by-paragraph document (first s) (second s)))])
       (define v (value (car line) (car old) (cdr old)))
       (if v (values (cons (list (car line) (cdr line) (car old) v) sets) removals) (values sets (cons (list (car line) (cdr line) (car old)) removals))))]))
(define (by-paragraph document from to)
  (define end (paragraph-end document from))
  (if (and end (< (add1 end) to)) (cons (cons from (add1 end)) (by-paragraph document (add1 end) to)) (list (cons from to))))

;; The rows of tables that are inserted or deleted as a whole: those that go, with all in them, the breaks of those that stay, and what the merged cells that
;; get smaller say no longer, (list from to key), and say then, (list from to key value). A row in which a merged cell begins that goes on in one that stays
;; is left as it is, and so is one that the file has in a part that is only shown.
(define (rows-in document from to goes?)
  (define breaks
    (remove-duplicates
     (for*/list ([p (in-list (changes-in document from to '(inserted deleted)))] [at (in-range (max from (first p)) (min to (second p)))]
                 #:when (eq? (hash-ref (property-set-at (document-properties document) at) 'ends #f) 'row))
       at)))
  (define tables
    (remove-duplicates (filter (lambda (t) (and t (hash-ref (text-table-properties t) 'word-table #f))) (map (lambda (at) (text-table-at document at)) breaks))
                       #:key text-table-from))
  (for/fold ([gone '()] [kept '()] [removals '()] [sets '()]) ([t (in-list tables)])
    (define-values (going staying)
      (partition (lambda (r) (goes? (text-table-row-properties r))) (filter (lambda (r) (memv (text-table-row-break r) breaks)) (text-table-rows t))))
    (define rows (rows-that-go t (for/list ([r (in-list going)] #:when (can-be-copied? t (text-table-row-index r))) (text-table-row-index r))))
    (define whole? (= (length rows) (length (text-table-rows t))))      ; a table that has no row left goes too
    (define-values (smaller single) (partition third (if whole? '() (spans-without t rows))))
    (values (append (if whole?
                        (list (cons (text-table-from t) (text-table-to t)))
                        (for/list ([r (in-list going)] #:when (memv (text-table-row-index r) rows)) (cons (text-table-row-from r) (text-table-row-to r))))
                    gone)
            (append (for/list ([r (in-list staying)]) (cons (text-table-row-break r) (add1 (text-table-row-break r)))) kept)
            (append (for/list ([m (in-list single)]) (list (first m) (add1 (first m)) (second m))) removals)
            (append (for/list ([m (in-list smaller)]) (list (first m) (add1 (first m)) (second m) (third m))) sets))))
