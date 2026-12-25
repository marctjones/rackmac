#lang racket/base
;; Collapsing a section of a text to its heading, in one view (rackmac #963). What the sections are is worked out from the document's outline (outline.rkt), so
;; every kind of text that has one can be folded, and a part does nothing for it.
;;
;; The view keeps what it folds beside its selection (workspace.rkt): it moves with the text, and opens when a caret comes into it, whoever put it there.
(require racket/contract/base racket/list
         (only-in "../rally/rally/editor.rkt" decoration-set replace-range sel-range-from sel-range-head sel-range-to selection-cursor selection-main selection-ranges)
         (only-in "../rackmac-kernel/part/text.rkt" document? document-text rope-length rope-line-end rope-offset->line rope-ref-string)
         "../rackmac-kernel/main.rkt" (only-in "entries.rkt" outline-entry-level outline-entry-position pressed-link) "menus.rkt" "outline.rkt" "workspace.rkt")
(provide (contract-out
          [fold-looks (-> view-state? list?)]                    ; the decorations for what a view folds
          [fold-link (-> workspace? view-id? exact-nonnegative-integer? any/c)]     ; what a click on its dots does, or #f
          [open-where-edited! (-> workspace? view-id? list? any)]))                 ; before edits that a person made in the view

;; ---- the sections -------------------------------------------------------------------------------------

;; What is under each heading, as (cons from to), in order: from the end of its line to before the next heading that is not under it. Without those that have
;; nothing under them.
(define (sections-in w view)
  (define value (let ([r (view-record w view)]) (and r (document-record-value r))))
  (cond
    [(not (document? value)) '()]
    [else
     (define text (document-text value))
     (define size (rope-length text))
     ;; a place without the line end before it, which in a file from Windows is two characters
     (define (back-over-end i)
       (define (is? k c) (and (> k 0) (string=? (rope-ref-string text (sub1 k) k) c)))
       (if (is? i "\n") (if (is? (sub1 i) "\r") (- i 2) (sub1 i)) i))
     (let loop ([entries (filter (lambda (e) (<= (outline-entry-position e) size)) (headings-in w view))])
       (cond
         [(null? entries) '()]
         [else
          (define e (first entries))
          (define after (findf (lambda (o) (<= (outline-entry-level o) (outline-entry-level e))) (rest entries)))
          (define from (let ([end (rope-line-end text (rope-offset->line text (outline-entry-position e)))]) (if (and (> end 0) (string=? (rope-ref-string text (sub1 end) end) "\r")) (sub1 end) end)))
          (define to (back-over-end (if after (outline-entry-position after) size)))
          (if (< from to) (cons (cons from to) (loop (rest entries))) (loop (rest entries)))]))]))

;; ---- how a fold shows ---------------------------------------------------------------------------------

;; Of a fold in another one nothing shows.
(define (outermost folds)
  (filter (lambda (f) (not (for/or ([o (in-list folds)]) (and (not (eq? o f)) (<= (fold-from o) (fold-from f)) (<= (fold-to f) (fold-to o)))))) folds))
(define (fold-looks v)
  (define folds (outermost (view-state-folds v)))
  (if (null? folds) '() (list (decoration-set (for/list ([f (in-list (sort folds < #:key fold-from))]) (replace-range (fold-from f) (fold-to f) " \u2026" #:style 'dim))))))
(define (fold-link w view place)
  (define v (view-of w view))
  (define f (and v (findf (lambda (f) (<= (fold-from f) place (sub1 (fold-to f)))) (outermost (view-state-folds v)))))
  (and f (pressed-link (fold-from f) (fold-to f) "" "" 'open-fold (list (fold-id f)))))
;; At the end of a fold the caret stands behind the dots, and what is typed there would not be seen.
(define (open-where-edited! w view edits)
  (define v (view-of w view))
  (define touched
    (for/list ([f (in-list (if v (view-state-folds v) '()))]
               #:when (for/or ([e (in-list edits)]) (and (< (fold-from f) (second e)) (<= (first e) (fold-to f)))))
      (fold-id f)))
  (unless (null? touched) (update-view! view #:opens touched)))

;; ---- the commands -------------------------------------------------------------------------------------

(define last-id 0)
(define (next-id!) (set! last-id (add1 last-id)) last-id)    ; only commands do, one after another
(define (has-sections? ctx) (and (context-view ctx) (document? (context-value ctx)) (pair? (headings-in (context-workspace ctx) (context-view ctx)))))
(define (has-folds? ctx) (let ([v (and (context-view ctx) (view-of (context-workspace ctx) (context-view ctx)))]) (and v (pair? (view-state-folds v)))))
(define (caret-in v) (let ([s (view-state-selection v)]) (if s (sel-range-head (selection-main s)) 0)))
(define (line-of ctx place) (rope-offset->line (document-text (context-value ctx)) place))
(define (folded? folds section) (findf (lambda (f) (and (= (fold-from f) (car section)) (= (fold-to f) (cdr section)))) folds))
;; sections: those to fold beside what is folded. A caret in one goes to the end of its heading.
(define (fold! ctx sections)
  (define view (context-view ctx))
  (define v (view-of (context-workspace ctx) view))
  (define folds (append (for/list ([s (in-list sections)]) (fold (next-id!) (car s) (cdr s))) (view-state-folds v)))
  (define selection (view-state-selection v))
  (define hidden
    (for*/list ([f (in-list (outermost folds))] #:when (and selection (for*/or ([r (in-list (selection-ranges selection))] [place (in-list (list (sel-range-from r) (sel-range-to r)))]) (< (fold-from f) place (fold-to f)))))
      (fold-from f)))
  (arrange! (view-change view (with-view v #:selection (if (null? hidden) selection (selection-cursor (first hidden))) #:folds folds))))

(define-command (collapse-section)
  #:title "&Collapse Section" #:help "Shows only the heading of the section that the caret is in, in this view." #:applies has-sections?
  (let* ([w (context-workspace ctx)] [v (view-of w (context-view ctx))] [caret (caret-in v)] [folds (view-state-folds v)]
         [around (filter (lambda (s) (and (<= (line-of ctx (car s)) (line-of ctx caret)) (<= caret (cdr s)) (not (folded? folds s)))) (sections-in w (context-view ctx)))])
    (when (null? around) (raise-user-error "There is no section here to collapse."))
    (fold! ctx (list (last around)))))
(define-command (expand-section)
  #:title "&Expand Section" #:help "Shows again what is under the heading at the caret." #:applies has-folds?
  (let* ([view (context-view ctx)] [v (view-of (context-workspace ctx) view)] [line (line-of ctx (caret-in v))]
         [here (filter (lambda (f) (<= (line-of ctx (fold-from f)) line (line-of ctx (fold-to f)))) (view-state-folds v))])
    (when (null? here) (raise-user-error "The section here is not collapsed."))
    (define gone (outermost here))
    (arrange! (view-change view (with-view v #:folds (filter (lambda (f) (not (memq f gone))) (view-state-folds v)))))))
(define-command (collapse-all)
  #:title "Collapse &All" #:help "Shows only the headings of the first level, in this view." #:applies has-sections?
  (let* ([w (context-workspace ctx)] [folds (view-state-folds (view-of w (context-view ctx)))])
    (fold! ctx (filter (lambda (s) (not (folded? folds s))) (sections-in w (context-view ctx))))))
(define-command (expand-all)
  #:title "E&xpand All" #:help "Shows again all that is collapsed in this view." #:applies has-folds?
  (let ([view (context-view ctx)]) (arrange! (view-change view (with-view (view-of (context-workspace ctx) view) #:folds '())))))
(define-command (open-fold [id number-type])
  #:title "Expand This Section" #:help "Shows what stands behind the dots that were clicked." #:applies context-view #:repeatable? #f
  (update-view! (context-view ctx) #:opens (list id)))

(for ([c (in-list '(collapse-section expand-section collapse-all expand-all))] [k (in-naturals 1)])
  (void (register! 'menu-item c (menu-item c 'view 15 (* 10 k)))))
(void (register! 'key-binding (key-chord "Mod+Alt+[") (invocation-template 'collapse-section '()))
      (register! 'key-binding (key-chord "Mod+Alt+]") (invocation-template 'expand-section '())))
