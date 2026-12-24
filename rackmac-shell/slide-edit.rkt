#lang racket/base
;; Changing the slides of a PowerPoint file, for the library rackmac/slides (docs/SLIDES.md): what each change makes of the file, and the elements in which a
;; person types words where they stand on the slide.
(require racket/contract/base
         (only-in "../rally/main.rkt" call-soon focus! set-property! signal signal-set! text-area)
         (only-in "../rally/draw.rkt" [rect-h bounds-h] [rect-w bounds-w] font)
         (only-in "../rally/element.rkt" constraints-max-h constraints-max-w define-element element-bounds element-children element-data element-descendants element-root-of event-type
                  has-state? intrinsic-size layout-child! place-child! properties property root-focused run-callback! size size-h size-w takes/c tight)
         (only-in "../rackmac-flow/main.rkt" flow-doc-blocks node-attrs)
         (only-in "../rackmac-kernel/command.rkt" context-value) (only-in "../rackmac-kernel/part/kernel.rkt" kind-value-data kind-value?)
         "../rackmac-kernel/presentation.rkt" (only-in "../rackmac-kernel/presentation-type.rkt" define-presentation-type)
         "../rackmac-slides/main.rkt" "../rackmac-pptx/edit.rkt" "../rackmac-pptx/file.rkt" "slide-view.rkt")
(provide slide-editor slide-editor-show! leaving
         (contract-out
          ;; The file after a change, or why it cannot be made. slide: its name (shown-slide-name). place: of the shape, or #f for the notes. old: the words there.
          [slide-file-with-words (-> presentation? string? (or/c #f list?) string? string? (or/c string? presentation?))]
          [slide-file-with-moved (-> presentation? string? exact-nonnegative-integer? (or/c string? presentation?))]
          [slide-file-with-copied (-> presentation? string? (or/c string? presentation?))]
          ;; A new, empty one after that slide, or at the end where there is no such slide; from this layout, or with #f from the one that fits there.
          [slide-file-with-added (-> presentation? (or/c #f string?) (or/c #f offered-layout?) (or/c string? presentation?))]
          [slide-layout-type any/c]                             ; an argument's: one of the layouts of the presentation in front
          [slide-file-without (-> presentation? string? (or/c string? presentation?))]
          [slide-file-place (-> presentation? string? (or/c #f exact-nonnegative-integer?))]       ; of a slide, from 0
          [slide-file-names (-> presentation? (listof string?))]
          ;; For a kind's apply: what leads from one to another, and that done.
          [slide-file-difference (-> presentation? presentation? any/c)]
          [slide-file-apply (-> any/c presentation? (values presentation? any/c))]))
;; (slide-editor large #:words signal #:hint signal #:on-change (lambda (words) any) #:on-leave (lambda () any)) -> an element with a slide-view in it and, once
;; (slide-editor-show! element place) says where, a box over that shape with the words; with #f it goes. on-leave: the box lost the keyboard, or Escape was pressed.
;; (leaving element (lambda () any)) -> an element with that one in it, which says when the keyboard has left it.

;; ---- the file ---------------------------------------------------------------------------------------

(define (or-why make) (with-handlers ([exn:fail:user? exn-message]) (make)))
(define (slide-file-with-words p slide place old new)
  (or-why (lambda () (if place (with-slide-words p slide place old new) (with-slide-notes p slide old new)))))
(define (slide-file-with-moved p slide to) (or-why (lambda () (with-slide-moved p slide to))))
(define (slide-file-with-copied p slide) (or-why (lambda () (with-slide-copied p slide))))
(define (slide-file-without p slide) (or-why (lambda () (without-slide p slide))))
(define (slide-file-with-added p slide layout)
  (or-why
   (lambda ()
     (define after (and slide (slide-file-place p slide) slide))
     (define its (if layout (offered-layout-part layout) (let ([l (layout-after p after)]) (and l (file-layout-part l)))))
     (if its (with-slide-added p its after) "This presentation has no layouts to make a slide from."))))
(define slide-file-names presentation-slides)
(define (slide-file-place p slide) (for/first ([s (in-list (presentation-slides p))] [i (in-naturals)] #:when (string=? s slide)) i))
(define slide-file-difference presentation-difference)
(define slide-file-apply presentation-apply)

;; A layout by the name that the person sees. Two masters may each have one of the same name.
(struct offered-layout (part name) #:transparent
  #:methods gen:presentable
  [(define (present-title l) (offered-layout-name l))
   (define (present-text l) (offered-layout-name l))])
(define (offered-layouts value)
  (define-values (all _counts)
    (for/fold ([all '()] [counts (hash)]) ([l (in-list (if (and (kind-value? value) (presentation? (kind-value-data value))) (presentation-layouts (kind-value-data value)) '()))])
      (define name (file-layout-name l))
      (define n (add1 (hash-ref counts name 0)))
      (values (cons (offered-layout (file-layout-part l) (if (= n 1) name (format "~a (~a)" name n))) all) (hash-set counts name n))))
  (reverse all))
(define-presentation-type slide-layout
  #:contract offered-layout? #:noun "layout" #:examples (list (offered-layout "ppt/slideLayouts/slideLayout1.xml" "Title Slide"))
  #:candidates (lambda (ctx) (offered-layouts (context-value ctx)))
  #:doc "A layout that a slide of the presentation in front can be made from.")

;; ---- who has the keyboard ---------------------------------------------------------------------------

(define-element leaving-element
  #:properties (properties [on-leave void #:contract (takes/c (-> any))])
  #:intrinsic (lambda (el) (intrinsic-size (car (element-children el))))
  #:layout (lambda (el c)
             (define inside (car (element-children el)))
             (define its (layout-child! inside c))
             (place-child! inside 0 0)
             its)
  #:on-event (lambda (el e)
               (when (eq? (event-type e) 'blur) (call-soon (lambda () (unless (keyboard-in? el) (run-callback! el 'on-leave)))))
               #f)
  #:role 'group)
;; Also while a menu is open that was asked for there.
(define (keyboard-in? el)
  (define root (element-root-of el))
  (define all (element-descendants el))
  (or (for/or ([e (in-list all)]) (has-state? e 'menu)) (and root (memq (root-focused root) all) #t)))
(define (leaving inside on-leave #:grow [grow 0]) (leaving-element inside #:grow grow #:on-leave on-leave))

;; ---- words on the slide -----------------------------------------------------------------------------

(define-values (least-w least-h) (values 160 44))
(define-element stage
  #:properties (properties [where #f measure])       ; of the slide, in its points: a rect, or #f
  #:intrinsic (lambda (_el) (size 60 60))
  #:layout (lambda (el c)
             (define-values (w h) (values (constraints-max-w c) (constraints-max-h c)))
             (define-values (large box) (apply values (element-children el)))
             (layout-child! large (tight w h))
             (place-child! large 0 0)
             (define its (property el 'where))
             (define-values (left top fit) (slide-view-fit large w h))
             (cond
               [(and its fit)
                (define box-w (min w (max least-w (* fit (rect-w its)))))
                (define box-h (min h (max least-h (* fit (rect-h its)))))
                (layout-child! box (tight box-w box-h))
                (place-child! box (max 0 (min (- w box-w) (+ left (* fit (rect-x its))))) (max 0 (min (- h box-h) (+ top (* fit (rect-y its))))))]
               [else (layout-child! box (tight 0 0)) (place-child! box 0 0)])
             (size w h))
  #:role 'group)

(define (slide-editor large #:words words #:hint [hint "Words on the slide"] #:on-change on-change #:on-leave on-leave #:grow [grow 1])
  (define shown? (signal #f))
  (define its-font (signal (font #:size 16)))
  (define field (text-area words #:name hint #:font its-font #:on-change on-change #:keys (hash 'escape on-leave) #:grow 1))
  (define holder (leaving-element field #:visible? shown? #:on-leave on-leave))
  (define el (stage large holder #:grow grow))
  (hash-set! (element-data el) 'show! (lambda (frame)
                          ;; the slide gets the keyboard back, unless the person has gone elsewhere with it
                          (when (and (not frame) (keyboard-in? holder)) (focus! large))
                          (when frame (signal-set! its-font (font-of large el frame)))
                          (signal-set! shown? (and frame #t))
                          (set-property! el 'where (and frame (frame-box frame)))
                          (when frame (focus! field))))
  el)
(define (slide-editor-show! el place)
  (define large (car (element-children el)))
  ((hash-ref (element-data el) 'show!) (and place (shown-slide-shape (property large 'shown) (property large 'index) place))))

;; About as large as the words on the slide are.
(define (font-of large el frame)
  (define b (element-bounds el))
  (define-values (_left _top fit) (slide-view-fit large (bounds-w b) (bounds-h b)))
  (define blocks (flow-doc-blocks (frame-content frame)))
  (define points (if (pair? blocks) (hash-ref (node-attrs (car blocks)) 'size 18.0) 18.0))
  (font #:size (max 11 (min 72 (* (or fit 1) points)))))
