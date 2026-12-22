#lang racket/base
;; The outline: a document's headings in a panel beside it. Choosing one puts the caret there.
;;
;; A kind of document has one when the registry says how to read it from a value; the shell knows nothing of headings:
;;
;;   (register! 'text-outline 'markdown (lambda (value) (list (outline-entry 1 "Summary" 0) ...)) #:scope (in-kind 'markdown))
;;
;; It is asked on every key while the outline shows, so it reads what a derived field has.
(require racket/contract/base racket/list racket/match (only-in racket/treelist list->treelist)
         (only-in "../rally/editor.rkt" sel-range-head selection-cursor selection-main)
         "../rackmac-kernel/main.rkt" "panel.rkt" "workspace.rkt")
(provide go-to-heading heading-type
         (contract-out
          [struct outline-entry ([level exact-positive-integer?] [title string?] [position exact-nonnegative-integer?])]))

(struct outline-entry (level title position) #:transparent)
(define-registry-kind text-outline
  #:key symbol? #:value (-> text-value? (listof outline-entry?))
  #:doc "The headings of a document's value, in order, for its outline.")

;; A heading with those under it. Its key is its title, so that typing above it does not make it another.
(struct heading (title position children)
  #:transparent
  #:methods gen:presentable
  [(define (present-text h) (heading-title h))
   (define (present-title h) (heading-title h))
   (define (present-key h) (heading-title h))
   (define (present-parts h) (list->treelist (heading-children h)))])

(define (nested entries)
  (match entries
    ['() '()]
    [(cons (outline-entry level title position) more)
     (define-values (under after) (splitf-at more (lambda (e) (> (outline-entry-level e) level))))
     (cons (heading title position (nested under)) (nested after))]))

(define (headings ctx)
  (define value (context-value ctx))
  (define readers (if (text-value? value) (resolve-every 'text-outline (context-scope ctx)) '()))
  (if (pair? readers) (nested ((entry-value (first readers)) value)) '()))

;; The heading the caret is under, or #f above the first.
(define (heading-at-caret ctx)
  (define view (and (context-view ctx) (view-of (context-workspace ctx) (context-view ctx))))
  (define selection (and view (view-state-selection view)))
  (define caret (if selection (sel-range-head (selection-main selection)) 0))
  (define (last-before hs)
    (for/fold ([found #f]) ([h (in-list hs)] #:when (<= (heading-position h) caret))
      (or (last-before (heading-children h)) h)))
  (last-before (headings ctx)))

(define-presentation-type heading
  #:contract heading? #:noun "heading" #:default 'go-to-heading #:examples (list (heading "Summary" 0 '()))
  #:doc "A heading of the document in front.")

(define-command (go-to-heading [heading heading-type #:from-subject])
  #:title "Go to Heading" #:help "Puts the caret at the heading." #:applies (lambda (ctx) (and (context-view ctx) #t))
  (let ([w (context-workspace ctx)] [view (context-view ctx)])
    (make-transaction 'workspace (view-change view (with-view (view-of w view) #:selection (selection-cursor (heading-position heading))))
                      #:base (workspace-version w) #:undoable? #f)))

(void (register! 'panel 'outline
                 (panel "Outline" 'sidebar headings #:type 'heading #:current heading-at-caret #:activate-on 'click #:empty "No headings")))
