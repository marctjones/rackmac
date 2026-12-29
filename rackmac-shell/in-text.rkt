#lang racket/base
;; `(require rackmac/in-text)` in a part with (view elements): for an element of the part's own that stands in a text, in place of some of its words, as an inline-view
;; of its decorations. Rally's names for what is round an element reach the whole window (docs/ELEMENTS.md), so a part has these in their place.
;;
;; A text-round is the text that an element stands in, as the element may know it: the document as this text shows it, and what is done there. It is asked for once the element
;; is laid out, or in what it gives while-attached!, and all of it is for the window's thread.
(require racket/contract/base racket/list
         (only-in "../rally/rally/main.rkt" focus! signal signal-map signal?) (only-in "../rally/rally/draw.rkt" rect-h rect-y)
         (only-in "../rally/rally/element.rkt" element-absolute-bounds element-ancestors element-data element-root-of element? event-type fire! look-properties make-wheel-event pointer-event-button pointer-event? root-focused semantics wheel-step)
         (only-in "../rally/rally/editor.rkt" text-view-select! text-view?)
         (only-in "../rackmac-kernel/window.rkt" call-window handed-over-ended?)
         (only-in "../rackmac-elements/handed.rkt" hand) (only-in "../rackmac-kernel/main.rkt" current-owner holds? owner-id view-state-modes view-state-selection)
         "completing.rkt" "inside.rkt" "link-layer.rkt" "look.rkt" (only-in "menus.rkt" context-menu-for) "note-drawings.rkt" "on-paper.rkt" "text-picture.rkt" "typing.rkt" "workspace.rkt")
(provide look-properties                     ; what every element has, for the front of an element's own #:properties
         ;; The element of a picture that a text names, for the inputs of an inline-view: #:target as it is written, #:words. The file is found from where the document is, and nothing is fetched.
         picture-in-text-type names-local-picture?
         ;; The charts and diagrams of rackmac/markdown.
         chart-extent draw-chart! diagram-drawing diagram-scale draw-diagram!
         (contract-out
          [picture-semantics (-> string? any/c)]                       ; what #:semantics gives for an element that is a picture with this name
          [caret-after-click (-> element? any/c boolean?)]             ; as #:on-event: a click puts the caret after it. Whether it was one
          [text-round-of (-> element? text-round?)]
          [text-round? (-> any/c boolean?)]
          [text-round-paper? (-> text-round? boolean?)]                ; whether the text is laid out for paper
          ;; Signals. The record of the document as this text shows it, or #f when it has gone; the selection there, or #f; the modes that are on; what the text is marked with, a
          ;; list of decoration sources, or #f where there is none; the font and the line spacing.
          [text-round-record (-> text-round? signal?)]
          [text-round-selection (-> text-round? signal?)]
          [text-round-modes (-> text-round? signal?)]
          [text-round-marks (-> text-round? (or/c #f signal?))]
          [text-round-font (-> text-round? signal?)]
          [text-round-line-spacing (-> text-round? signal?)]
          ;; For a part with (documents change). edits: from, to and the text that goes there, each. As typing there does it: the window does not wait, and what was typed shows. Whether it was taken.
          [edit-round! (-> text-round? (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?)) boolean?)]
          [select-round! (-> text-round? any/c void?)]                 ; while the element has the keyboard: where in the text the commands act
          [hear-round! (-> text-round? (-> any) (-> any))]             ; calls it when the text gets the keyboard, until what this gives is called
          [round-focused? (-> text-round? boolean?)]                   ; whether the text itself has the keyboard, and not what stands in it
          [focus-round! (-> text-round? exact-nonnegative-integer? exact-nonnegative-integer? boolean?)]      ; the keyboard goes to the text, with this stretch of it selected. Whether it is there
          [show-in-round! (-> text-round? real? real? any)]            ; the text scrolls so that this stretch of the element's height is in sight
          [complete-as-round! (-> text-round? element? any)]           ; a text view of the element's own offers what the text would while a person types
          [menu-of-round (-> text-round? any/c)]))                     ; what a click with the other button shows in the text, for a text view's #:context-menu

(define (picture-semantics name) (semantics #:role 'image #:name name))
;; As the kernel, and on the thread that asks: only the window's has to do with elements and signals, and a kernels-own procedure runs on another one.
(define-syntax-rule (define-as-kernels (name . arguments) body ...) (define (name . arguments) (call-window (lambda () body ...))))
(define-as-kernels (caret-after-click el e)
  (and (pointer-event? e) (eq? (event-type e) 'click) (eq? (pointer-event-button e) 'left)
       (let ([text (findf text-view? (element-ancestors el))] [range (hash-ref (element-data el) 'text-range #f)])      ; text-range: Rally's, where the text has it
         (when (and text range) (text-view-select! text (cdr range) (cdr range)))
         #t)))

;; ---- the text round an element ----------------------------------------------------------------------

(struct text-round (element view paper? record selection modes marks font line-spacing) #:authentic)
(define-as-kernels (text-round-of el)
  (define view (view-round el))
  (define p (current-paper))
  (define shown (if p (signal (for-paper-workspace p)) shown-signal))
  (define (of-view get equal) (signal-map (lambda (w) (let ([v (view-of w view)]) (and v (get v)))) shown #:equal? equal))
  (define look (text-look-in view))
  (text-round el view (and p #t)
              (signal-map (lambda (w) (view-record w view)) shown #:equal? eq?) (of-view view-state-selection equal?) (of-view view-state-modes equal?)
              (marks-round el) (signal-map text-look-font look) (signal-map text-look-line-spacing look)))
(define (outer r) (findf text-view? (element-ancestors (text-round-element r))))

;; Asked before the kernel does it, since elements alone give no part the right to change a document.
(define (edit-round! r edits)
  (define o (current-owner))
  (unless (holds? o '(documents change)) (raise-user-error 'edit-round! "~a may not change the text round its element: it was not given (documents change)" (owner-id o)))
  (edit-as-typed! r edits))
(define-as-kernels (edit-as-typed! r edits) (and (memq (send-edits! (text-round-view r) 'edit-text edits) '(done running)) #t))
(define-as-kernels (select-round! r selection) (select-inside! (text-round-view r) selection))
;; Handed over here and not inside, or it would run as the kernel.
(define (hear-round! r proc)
  (define given (hand proc))
  (call-window (lambda () (hear-outside! (text-round-view r) (lambda () (unless (handed-over-ended? given) (given)))))))
(define-as-kernels (round-focused? r)
  (define root (element-root-of (text-round-element r)))
  (and root (eq? (root-focused root) (outer r))))
(define-as-kernels (focus-round! r from to)
  (define text (outer r))
  (when text
    (focus! text)
    (text-view-select! text from to))
  (and text #t))
(define-as-kernels (complete-as-round! r inner) (offer-completions! inner (text-round-view r)))
(define-as-kernels (menu-of-round r) (context-menu-for (text-round-view r)))
;; The text scrolls as little as it takes for a stretch of the element's height to be in sight.
(define-as-kernels (show-in-round! r top bottom)
  (define text (outer r))
  (when text
    (define pane (element-absolute-bounds text))
    (define start (rect-y (element-absolute-bounds (text-round-element r))))
    (define too-high (- (rect-y pane) (+ start top)))
    (define too-low (- (+ start bottom) (+ (rect-y pane) (rect-h pane))))
    (define (scroll! pixels) (fire! text (make-wheel-event #:dy (/ pixels wheel-step))))
    (cond [(positive? too-high) (scroll! (- too-high))]
          [(positive? too-low) (scroll! too-low)])))
