#lang racket/base
;; The outline: a document's headings in a list beside it. Choosing one puts the caret there.
;;
;; A kind of document has one when the registry says how to read it from a value; the shell knows nothing of headings:
;;
;;   (register! 'text-outline 'markdown (lambda (value) (list (outline-entry 1 "Summary" 0) ...)) #:scope (in-kind 'markdown))
;;
;; It is asked on every key while the outline shows, so it reads what a derived field has. Whether the outline shows is a mode
;; of the view, 'outline.
(require racket/contract/base racket/list
         (only-in "../rally/main.rkt" column computed element? list-source list-view row signal-map signal-peek signal-ref text)
         (only-in "../rally/editor.rkt" sel-range-head selection-cursor selection-main)
         "../rackmac-kernel/main.rkt" "menus.rkt" "workspace.rkt")
(provide show-outline
         (contract-out
          [struct outline-entry ([level exact-positive-integer?] [title string?] [position exact-nonnegative-integer?])]
          [beside-outline (-> element? element?)]))

(struct outline-entry (level title position) #:transparent)
(define-registry-kind text-outline
  #:key symbol? #:value (-> text-value? (listof outline-entry?))
  #:doc "The headings of a document's value, in order, for its outline.")

;; The front view's entries, or #f where its kind has no outline.
(define (entries-in w view)
  (define record (and view (view-record w view)))
  (define reader (and record (text-value? (document-record-value record)) (outline-reader w view)))
  (and reader (with-handlers ([exn:fail? (lambda (_e) '())]) (reader (document-record-value record)))))
(define (outline-reader w view)
  (define found (resolve-every 'text-outline (scope-chain w (current-registry) view)))
  (and (pair? found) (entry-value (first found))))
(define (on? w view)
  (define v (and view (view-of w view)))
  (and v (memq 'outline (view-state-modes v)) #t))

;; ---- the panel --------------------------------------------------------------------------------------

;; What the list shows of an entry. Without its place, so that typing above a heading makes no new list.
(struct item (index level title) #:transparent)

(define (beside-outline documents)
  (define entries
    (signal-map (lambda (w) (let ([view (active-view w)]) (or (and (on? w view) (entries-in w view)) '()))) workspace-signal))
  (define showing? (signal-map (lambda (w) (let ([view (active-view w)]) (and (on? w view) (outline-reader w view) #t))) workspace-signal))
  (define items
    (signal-map (lambda (es) (for/list ([e (in-list es)] [i (in-naturals)]) (item i (outline-entry-level e) (outline-entry-title e))))
                entries))
  ;; the heading the caret is under
  (define current
    (computed (lambda ()
                (define w (signal-ref workspace-signal))
                (define v (let ([view (active-view w)]) (and view (view-of w view))))
                (define selection (and v (view-state-selection v)))
                (define caret (if selection (sel-range-head (selection-main selection)) 0))
                (for/last ([e (in-list (signal-ref entries))] [i (in-naturals)] #:when (<= (outline-entry-position e) caret)) i))))
  (define (go! chosen)
    (define view (active-view (signal-peek workspace-signal)))
    (define now (signal-peek entries))
    (when (and view chosen (< (item-index chosen) (length now)) (not (eqv? (item-index chosen) (signal-peek current))))
      (update-view! view #:selection (selection-cursor (outline-entry-position (list-ref now (item-index chosen)))))))
  (define panel
    (column #:width 220 #:visible? showing?
            (list-view #:name "Outline" #:grow 1 #:empty "No headings"
                       #:source (signal-map (lambda (its) (list-source its #:key item-index #:label item-title)) items)
                       #:row (lambda (i _selected?) (row (column #:width (* 14 (sub1 (item-level i)))) (text (item-title i) #:grow 1)))
                       #:selected current #:on-select go!)))
  (row #:grow 1 #:align 'stretch panel documents))

;; ---- the command ------------------------------------------------------------------------------------

(define-command (show-outline)
  #:title "Show &Outline"
  #:help "Shows the document's headings beside it, or hides them."
  #:applies (lambda (ctx) (and (context-view ctx) (outline-reader (context-workspace ctx) (context-view ctx)) #t))
  (let ([w (context-workspace ctx)] [view (context-view ctx)])
    (make-transaction 'workspace (mode-change view 'outline (not (on? w view))) #:base (workspace-version w) #:undoable? #f)))
(register! 'mode 'outline (mode-spec 'outline "Outline" "Shows a document's headings beside it." '()))
(register! 'menu-item 'show-outline (menu-item 'show-outline 'view 10 20))
