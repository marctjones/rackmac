#lang rackmac/part
;; Tracked changes in the Review menu: turned on and off, and accepted or rejected, one by one or all. They also work on a change in the panel
;; Comments, by a right click there. With none given it is the one that the caret is in, or all that is selected.
(require racket/list rackmac/shell rackmac/text "format.rkt" "tracked.rkt" "typing.rkt")
(provide add-change-commands! resolved)

(define (add-change-commands! here)
  (define (add! name title help run order #:keys [keys #f] #:arguments [arguments '()])
    (add-command! here name title help run keys 20 order #:menu 'word-review #:arguments arguments))
  (define note (make-argument 'note margin-note-type #:from-subject? #t #:optional? #t))
  (add! 'word-track-changes "&Track Changes" "Shows what is typed and deleted from now on as changes, or no longer." track! 10 #:keys "Mod+Shift+E")
  (add! 'word-accept "&Accept Change" "Makes the change here final." (one #t "Accept Change") 20 #:arguments (list note))
  (add! 'word-reject "Re&ject Change" "Takes the change here back." (one #f "Reject Change") 30 #:arguments (list note))
  (add! 'word-accept-all "Accept A&ll Changes" "Makes every change in the document final." (all #t "Accept All Changes") 40)
  (add! 'word-reject-all "Reject All Cha&nges" "Takes every change in the document back." (all #f "Reject All Changes") 50)
  (register! 'status-segment 'word-tracking
             (status-segment (lambda (ctx) (and (document? (context-value ctx)) (tracking? (context-value ctx)) "Tracking Changes")) 'word-track-changes 25) #:scope here))

(define (size document) (rope-length (document-text document)))

(define (track! ctx)
  (define document (context-value ctx))
  (define n (size document))
  (unless (for/or ([p (in-list (property-set->list (document-properties document)))]) (eq? (third p) 'word-paragraph)) (error "This document cannot be changed here."))
  (if (tracking? document)
      (commit-always! ctx "Stop Tracking" (text-change document '() #:remove (list (list 0 n 'word-tracking))))
      (commit-always! ctx "Track Changes" (text-change document '() #:set (list (list 0 n 'word-tracking #t))))))

;; ---- which change ---------------------------------------------------------------------------------------

(define (changes-in document from to)
  (filter (lambda (p) (memq (third p) '(inserted deleted))) (property-set-in (document-properties document) from to)))

(define ((one accept? label) ctx note)
  (define document (context-value ctx))
  (define-values (from to) (let ([s (context-selection ctx)]) (if note (values (margin-note-position note) (margin-note-position note)) (values (first s) (second s)))))
  (define (resolve! from to)
    (define change (resolved document from to accept?))
    (unless change (error "That part of the document cannot be changed here."))
    (commit-always! ctx label change))
  (cond
    [(< from to) (if (null? (changes-in document from to)) (error "There is no tracked change here.") (resolve! from to))]
    [else
     (define near (changes-in document (max 0 (sub1 from)) (min (size document) (add1 from))))
     ;; the one that goes on after the caret before the one that ends at it
     (define here (or (findf (lambda (p) (<= (first p) from (sub1 (second p)))) near) (findf (lambda (p) (= (second p) from)) near)))
     (if here (resolve! (first here) (second here)) (error "There is no tracked change here."))]))

(define ((all accept? label) ctx)
  (define document (context-value ctx))
  (when (null? (changes-in document 0 (size document))) (error "There are no tracked changes in this document."))
  (define change (resolved document 0 (size document) accept?))
  (unless change (error "That part of the document cannot be changed here."))
  (commit-always! ctx label change))

;; ---- accepted and rejected --------------------------------------------------------------------------------

;; The change that makes those of from..to final or takes them back, or #f when none of them can be.
(define (resolved document from to accept?)
  (define properties (document-properties document))
  (define (goes? said) (hash-has-key? said (if accept? 'deleted 'inserted)))
  (define its (changes-in document from to))
  (define edges (sort (remove-duplicates (append (list from to) (filter (lambda (at) (< from at to)) (append (map first its) (map second its))))) <))
  (define-values (rows-gone rows-kept) (rows-in document from to goes?))
  (define (in-gone-row? a) (for/or ([r (in-list rows-gone)]) (<= (car r) a (sub1 (cdr r)))))
  ;; (cons from to) each: what goes, and what stays and is a change no longer
  (define-values (gone plain)
    (for*/fold ([gone rows-gone] [plain rows-kept] #:result (values (sort gone < #:key car) plain))
               ([part (in-list (map cons (drop-right edges 1) (rest edges)))]
                [said (in-value (property-set-at properties (car part)))]
                #:when (or (hash-has-key? said 'inserted) (hash-has-key? said 'deleted))
                [s (in-list (whole-stretches document (car part) (cdr part)))]
                #:unless (in-gone-row? (car s)))
      (cond [(goes? said)
             (define deleted (deletable document (car s) (cdr s)))
             ;; a break that must stay, such as a cell's last one, is an ordinary one from then on
             (values (append deleted gone) (append (between (car s) (cdr s) deleted) plain))]
            [else (values gone (cons s plain))])))
  (define edits (for/list ([g (in-list gone)]) (list (car g) (cdr g) "")))
  (and (or (pair? gone) (pair? plain))
       (text-change document edits
                    #:remove (for*/list ([p (in-list plain)] [key (in-list '(inserted deleted word-moved))])
                               (list (moved-place edits (car p)) (+ (moved-place edits (car p)) (- (cdr p) (car p))) key)))))

;; What of from..to is in none of these, which are in order.
(define (between from to stretches)
  (define-values (found at)
    (for/fold ([found '()] [at from]) ([s (in-list stretches)]) (values (if (< at (car s)) (cons (cons at (car s)) found) found) (cdr s))))
  (if (< at to) (cons (cons at to) found) found))

;; The rows of tables that are inserted or deleted as a whole: those that go, with all in them, and the breaks of those that stay. A row with merged
;; cells, or one that the file has in a part that is only shown, is left as it is.
(define (rows-in document from to goes?)
  (define text (document-text document))
  (define breaks
    (for*/list ([p (in-list (changes-in document from to))] [at (in-range (max from (first p)) (min to (second p)))]
                #:when (eq? (hash-ref (property-set-at (document-properties document) at) 'ends #f) 'row))
      at))
  (define-values (gone kept)
    (for/fold ([gone '()] [kept '()]) ([at (in-list (remove-duplicates breaks))])
      (define t (text-table-at document at))
      (define r (and t (hash-ref (text-table-properties t) 'word-table #f) (findf (lambda (r) (eqv? (text-table-row-break r) at)) (text-table-rows t))))
      (cond [(not r) (values gone kept)]
            [(not (goes? (text-table-row-properties r))) (values gone (cons (cons at (add1 at)) kept))]
            [(for/and ([c (in-range (text-table-column-count t))])
               (let ([cell (text-table-cell-ref t (text-table-row-index r) c)])
                 (and cell (= (text-table-cell-row-span cell) 1) (hash-ref (text-table-cell-properties cell) 'word-paragraph #f))))
             (values (cons (cons (text-table-row-from r) (text-table-row-to r)) gone) kept)]
            [else (values gone kept)])))
  ;; a table that has no row left goes too
  (define whole
    (remove-duplicates
     (for*/list ([g (in-list gone)] [t (in-value (text-table-at document (car g)))]
                 #:when (for/and ([r (in-list (text-table-rows t))]) (member (cons (text-table-row-from r) (text-table-row-to r)) gone)))
       (cons (text-table-from t) (text-table-to t)))))
  (values (append whole (filter (lambda (g) (not (for/or ([w (in-list whole)]) (<= (car w) (car g) (sub1 (cdr w)))))) gone)) kept))
