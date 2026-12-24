#lang racket/base
;; A text document in a pane: Rally's text view over the document's value. The view holds no text of its own. What a person
;; types is an edit-text command; the view then shows the document the service has, whoever changed it. The selection goes both
;; ways too: what a person selects is in the workspace for commands to read, and a command that moves it moves it here.
(require racket/contract/base
         (only-in "../rally/main.rkt" call-after computed default-text-keymap signal-map signal-observe! signal-peek signal-ref while-attached!)
         (only-in "../rally/editor.rkt" changes-replacements make-editor-state text-view text-view-scroll-to! text-view-set-selection!
                  text-view-state-of text-view-state-selection text-view? transaction-changes)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/text.rkt" document-properties document-text make-document string->rope)
         (only-in "commands.rkt") "decorations.rkt" "look.rkt" "workspace.rkt")   ; commands.rkt registers edit-text
(provide (contract-out [text-pane (-> view-id? text-view?)]))

;; Undo is the history part's, for every kind of document, and Bold and Italic are a kind's own commands: without commands of those
;; names in its keys the view leaves them to the menu.
(define keymap
  (for/hash ([(key command) (in-hash (default-text-keymap))] #:unless (memq command '(undo redo bold italic))) (values key command)))

(define nothing (new-document-record 1 'text (make-document (string->rope "")) #f))
(define scroll-pause 200)   ; ms without scrolling before the place is recorded

(define (text-pane view)
  ;; Closed, a view is out of the workspace before its element is out of the window.
  (define record (signal-map (lambda (w) (or (view-record w view) nothing)) workspace-signal #:equal? eq?))
  (define value (signal-map document-record-value record #:equal? eq?))
  (define modes (signal-map (lambda (w) (view-modes w view)) workspace-signal))
  (define look (text-look-in view))
  (define pane
    (text-view (signal-map (lambda (v) (make-editor-state (document-text v) #:properties (document-properties v))) value #:equal? eq?)
               #:grow 1 #:name "Document" #:keymap keymap
               #:font (signal-map text-look-font look) #:wrap? (signal-map text-look-wrap? look)
               #:line-spacing (signal-map text-look-line-spacing look) #:on-zoom zoom-text!
               #:decorations (computed (lambda ()
                                         (signal-ref modes)
                                         (decorations-for (signal-ref record) (signal-peek workspace-signal) view)))
               #:on-change (lambda (_state edit)
                             (define version (document-record-version (view-record (signal-peek workspace-signal) view)))
                             (run! view 'edit-text #:source 'key (changes-replacements (transaction-changes edit)) version))
               #:on-selection (lambda (_from _to) (update-view! view #:selection (selected pane)))
               #:on-scroll (lambda (position)
                             (forget-scroll!)
                             (set! forget-scroll! (call-after scroll-pause (lambda () (update-view! view #:scroll position)))))))
  (define forget-scroll! void)
  (define (select! selection)
    (when (and selection (not (equal? selection (selected pane)))) (text-view-set-selection! pane selection)))
  (define start (view-of (signal-peek workspace-signal) view))
  (when start
    (select! (view-state-selection start))
    (when (view-state-scroll start) (text-view-scroll-to! pane (view-state-scroll start))))
  (while-attached! pane (lambda ()
                          (define selection (signal-map (lambda (w) (let ([v (view-of w view)]) (and v (view-state-selection v)))) workspace-signal))
                          (signal-observe! selection select!))))
(define (selected pane) (text-view-state-selection (text-view-state-of pane)))
