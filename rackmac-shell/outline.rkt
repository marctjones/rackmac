#lang racket/base
;; The outline: a document's headings in a panel beside it. Choosing one puts the caret there.
;;
;; A kind of document has one when the registry says how to read it from a record; the shell knows nothing of headings:
;;
;;   (register! 'text-outline 'markdown (lambda (record) (list (outline-entry 1 "Summary" 0) ...)) #:scope (in-kind 'markdown))
;;
;; It is asked on every key while the outline shows, so it reads what was computed in the background (derived.rkt).
;;
;; Which headings show, and which are under which, says the service `outline`, whose provider is a part. It is given their levels and
;; titles, and is asked again only when one of those changes.
(require racket/contract/base racket/list
         (only-in "../rally/rally/main.rkt" signal-ref)
         (only-in "../rally/rally/editor.rkt" sel-range-head selection-cursor selection-main)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/text.rkt" [document? text?]) "entries.rkt" "jumps.rkt" "panel.rkt" "registry-changes.rkt" "workspace.rkt")
(provide go-to-heading heading-type (struct-out outline-entry)
         (contract-out
          ;; For the documents that show in a view of their own and are no text: proc is given the view and a heading's position.
          [go-to-headings-with! (-> (-> view-id? exact-nonnegative-integer? any) void?)]
          [headings-in (-> workspace? view-id? (listof outline-entry?))]))   ; none until they were worked out

(define-registry-kind text-outline
  #:key symbol? #:value (-> document-record? (listof outline-entry?))
  #:doc "The headings of a document, in order, for its outline.")

;; For a kind with a view of its own, whose view keeps in its scroll where it stands: the position of the heading that this is under.
(define-registry-kind outline-place
  #:key symbol? #:value (-> document-record? any/c (or/c #f exact-nonnegative-integer?))
  #:doc "Says which heading of the outline a view of a kind's own is at.")

;; Given (level . title) of each heading in order, it answers with the rows. The value of a row is the number of its heading, from 0.
(define slot-doc "Says how the headings of a document are shown in its outline.")
(void
 (register! 'service-slot 'outline
            (make-service-slot 'outline (-> (listof (cons/c exact-positive-integer? string?)) (listof panel-item?)) #f #:deadline 200 #:doc slot-doc)
            #:doc slot-doc)
 (register! 'setting 'services.outline
            (make-setting-spec 'services.outline symbol? 'default #:doc "Which provider the service outline uses.")))

;; ---- the rows ---------------------------------------------------------------------------------------

(define provider (following (lambda (chain) (provider-of 'outline chain)) active-view))

;; The last answer, and what it was the answer to.
(struct answer (question provider items))
(define last-answer (answer #f #f '()))
(define (items-for entries chain)
  (define question (for/list ([e (in-list entries)]) (cons (outline-entry-level e) (outline-entry-title e))))
  (define now (signal-ref provider))
  (unless (and (equal? now (answer-provider last-answer)) (equal? question (answer-question last-answer)))
    (set! last-answer (answer question now '()))   ; one that fails is not asked the same at every key
    (unless (null? question) (set! last-answer (answer question now ((service-ref 'outline chain) question)))))
  (answer-items last-answer))

;; The same rows with the headings themselves as their values.
(define (with-headings items headings)
  (for*/list ([i (in-list items)]
              [n (in-value (panel-item-value i))]
              #:when (and (exact-nonnegative-integer? n) (< n (vector-length headings))))
    (struct-copy panel-item i [value (vector-ref headings n)] [children (with-headings (panel-item-children i) headings)])))

(define (headings-of record chain)
  (define readers (if record (resolve-every 'text-outline chain) '()))
  (cond
    [(null? readers) '()]
    [else
     (define reader (entry-value (first readers)))
     (define asked (cons (entry-id (first readers)) (functions-now)))
     (define last-read (hash-ref read-headings record #f))
     (cond
       [(and last-read (equal? (car last-read) asked)) (cdr last-read)]
       [else
        (define headings (reader record))
        (hash-set! read-headings record (cons asked headings))
        headings])]))
;; The menus and the toolbar ask at every move of the caret whether there are any, and the document is the same then: record -> (cons asked headings), where asked says which reader it was, and how its functions stood
(define read-headings (make-ephemeron-hasheq))
(define (headings-in w view) (headings-of (view-record w view) (chain-at w view)))

(define (rows ctx)
  (define entries (headings-of (context-record ctx) (context-scope ctx)))
  (with-headings (items-for entries (context-scope ctx)) (list->vector entries)))
;; Both what the panel shows and where the caret is in it are asked for one record, one after the other.
(define last-rows (cons #f '()))
(define (outline-rows ctx)
  (define asked (list (context-record ctx) (cons (signal-ref provider) (functions-now))))
  (unless (and (car last-rows) (eq? (first asked) (first (car last-rows))) (equal? (second asked) (second (car last-rows))))
    (set! last-rows (cons asked (rows ctx))))
  (cdr last-rows))

;; The heading the caret is under, of those that show, or #f above the first.
(define (heading-at-caret ctx)
  (define view (and (context-view ctx) (view-of (context-workspace ctx) (context-view ctx))))
  (define selection (and view (view-state-selection view)))
  (define places (if (and view (not (text? (context-value ctx)))) (resolve-every 'outline-place (context-scope ctx)) '()))
  (define caret
    (cond [(pair? places) (or ((entry-value (first places)) (context-record ctx) (view-state-scroll view)) -1)]
          [selection (sel-range-head (selection-main selection))]
          [else 0]))
  (let last-before ([items (outline-rows ctx)] [found #f])
    (for/fold ([found found]) ([i (in-list items)])
      (define h (panel-item-value i))
      (last-before (panel-item-children i)
                   (if (and (<= (outline-entry-position h) caret) (or (not found) (>= (outline-entry-position h) (outline-entry-position found)))) h found)))))

;; ---- the panel --------------------------------------------------------------------------------------

(define-presentation-type heading
  #:contract outline-entry? #:noun "heading" #:default 'go-to-heading #:examples (list (outline-entry 1 "Summary" 0))
  #:doc "A heading of the document in front.")

(define-command (go-to-heading [heading heading-type #:from-subject])
  #:title "Go to Heading" #:help "Puts the caret at the heading." #:applies (lambda (ctx) (and (context-view ctx) #t))
  (let ([w (context-workspace ctx)] [view (context-view ctx)])
    (leaving!)
    (if (text? (context-value ctx))
        (arrange! (view-change view (with-view (view-of w view) #:selection (selection-cursor (outline-entry-position heading)))))
        (go-to-heading-in-view view (outline-entry-position heading)))))
(define go-to-heading-in-view void)
(define (go-to-headings-with! proc) (set! go-to-heading-in-view proc))

(void (register! 'panel 'outline
                 (panel "Outline" 'sidebar outline-rows #:type 'heading #:current heading-at-caret #:activate-on 'click #:empty "No headings")))
