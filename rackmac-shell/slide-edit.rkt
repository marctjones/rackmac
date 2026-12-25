#lang racket/base
;; Changing the slides of a PowerPoint file, for the library rackmac/slides (docs/SLIDES.md): what each change makes of the file, and the elements in which a
;; person types words where they stand on the slide.
(require racket/contract/base racket/list
         (only-in "../rally/rally/main.rkt" call-soon focus! menu? set-property! signal signal-map signal-peek signal-set! text-area) (only-in "../rally/rally/editor.rkt" style-range text-style text-view-select! text-view-selection)
         (only-in "../rally/rally/draw.rkt" picture? write-picture [rect-h bounds-h] [rect-w bounds-w] font)
         (only-in "../rally/rally/element.rkt" constraints-max-h constraints-max-w define-element element-bounds element-children element-data element-descendants element-root-of event-mods event-type key-event-key
                  has-state? intrinsic-size layout-child! place-child! properties property root-focused run-callback! size size-h size-w takes/c tight)
         (only-in "../rackmac-flow/main.rkt" flow-doc-blocks node-attrs)
         (only-in "../rackmac-kernel/command.rkt" context-value) (only-in "../rackmac-kernel/part/kernel.rkt" kind-value-data kind-value?)
         "../rackmac-kernel/presentation.rkt" (only-in "../rackmac-kernel/presentation-type.rkt" define-presentation-type)
         "../rackmac-slides/main.rkt" "../rackmac-pptx/edit.rkt" "../rackmac-pptx/file.rkt" "../rackmac-pptx/look.rkt" (only-in "../rackmac-pptx/main.rkt" movable? paragraph-look-stretches) "../rackmac-pptx/objects.rkt" "../rackmac-pptx/paint.rkt" "../rackmac-pptx/paste.rkt" "../rackmac-pptx/table-edit.rkt" "../rackmac-pptx/things.rkt" "photo.rkt" "typed-address.rkt" "shown-picture.rkt" "slide-view.rkt")
(provide slide-editor slide-editor-show! slide-editor-select! slide-editor-relook! slide-editor-range leaving
         (contract-out
          ;; The file after a change, or why it cannot be made. slide: its name (shown-slide-name). place: of the shape, or #f for the notes. old: the words there.
          [slide-file-with-words (-> presentation? string? (or/c #f list?) string? string? (or/c string? presentation?))]
          ;; Another picture there, from a file's bytes; and a thing in another place or as large as that, both as #:on-box of a slide-view gives them.
          [slide-file-with-picture (-> presentation? any/c bytes? (or/c string? presentation?))]      ; chosen: a slide-selection
          ;; How the chosen words look: change as look-change/c has it (rackmac-pptx/look.rkt), such as 'bold or (cons 'size 24).
          [slide-file-with-look (-> presentation? any/c look-change/c (or/c string? presentation?))]
          [slide-file-with-paint (-> presentation? any/c paint/c (or/c string? presentation?))]                  ; the fill or the line of what is chosen
          ;; The chosen words a link to an address, as a person types it, or with #f no longer one.
          [slide-file-with-link (-> presentation? any/c (or/c #f string?) (or/c string? presentation?))]
          [slide-selection-link (-> any/c (or/c #f string?))]   ; the address of the link that something is chosen of
          [slide-paint-type any/c]                              ; an argument's: a colour or none, whose slide-paint-code is as '#rrggbb or 'none
          [slide-paint-code (-> any/c (or/c 'none string?))]
          [slide-color-type any/c]                              ; an argument's: a colour for text, whose slide-color-code is as '#rrggbb
          [slide-color-code (-> any/c string?)]
          ;; Something new on that slide, in the middle and on top: 'text-box, 'line, (cons 'shape form) or (list 'table columns rows); or a picture from a file's
          ;; bytes. What is chosen taken out, or put on top of the others: to is 'front, 'back, 'forward or 'backward.
          [slide-file-with-thing (-> presentation? string? any/c (or/c string? presentation?))]
          [slide-file-with-picture-added (-> presentation? string? bytes? (or/c string? presentation?))]
          ;; What is chosen on a slide of this file, to be pasted, or #f with nothing chosen; and what may come from another program: words or a picture.
          [slide-copied (-> presentation? any/c (or/c #f copied-thing?))]
          [slide-pasted (-> (or/c copied-thing? string? picture?) any/c)]                                        ; as a value that a command can be given
          [slide-file-with-pasted (-> presentation? string? any/c (or/c string? presentation?))]
          [slide-file-with-cut (-> presentation? any/c (or/c string? presentation?))]                            ; the same, but only what can be pasted again
          [slide-file-without-thing (-> presentation? any/c (or/c string? presentation?))]                       ; chosen: a slide-selection
          [slide-file-with-thing-order (-> presentation? any/c symbol? (or/c string? presentation?))]
          [slide-file-with-table (-> presentation? any/c table-change/c (or/c string? presentation?))]            ; the rows and columns of the chosen cell's
          [slide-shape-type any/c]                              ; an argument's: a simple shape, whose slide-shape-form slide-file-with-thing takes
          [slide-shape-form (-> any/c any/c)]
          [slide-thing-moved (-> movable? rect? any/c)]         ; the thing and its new box as one value, which a command can be given
          [slide-file-with-box (-> presentation? string? any/c (or/c string? presentation?))]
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
;; (slide-editor-show! element place) says where, a box over that shape with the words; with #f it goes. (slide-editor-relook! element place): the slide was read again, and
;; the words may look otherwise. on-selection: other letters are selected, which
;; (slide-editor-range element) says, a pair of places. on-tab: is given whether Shift is
;; held too, and says whether it did something; otherwise Tab leaves the box. on-leave: the box lost the keyboard, or Escape was pressed.
;; on-return: the box that went is given the keyboard back, as when a question was answered that a command asked. (slide-editor-select! element range): these letters.
;; (leaving element (lambda () any) #:on-enter (lambda () any)) -> an element with that one in it, which says when the keyboard has left it, or has come.

;; ---- the file ---------------------------------------------------------------------------------------

(define (or-why make) (with-handlers ([exn:fail:user? exn-message]) (make)))
(define (slide-file-with-words p slide place old new)
  (or-why (lambda () (if place (with-slide-words p slide place old new) (with-slide-notes p slide old new)))))
(struct thing-moved (thing box) #:transparent
  #:methods gen:presentable
  [(define (present-title m) (let ([b (thing-moved-box m)]) (format "to ~a, ~a" (round (rect-x b)) (round (rect-y b)))))
   (define (present-text m) (present-title m))])
(define (slide-thing-moved m box) (thing-moved m box))
(define (slide-file-with-box p slide moved) (or-why (lambda () (with-slide-box p slide (thing-moved-thing moved) (thing-moved-box moved)))))
(define (slide-file-with-look p chosen change)
  (define range (slide-selection-range chosen))
  (define-values (slide place words) (values (slide-selection-name chosen) (slide-selection-place chosen) (slide-selection-words chosen)))
  (if (and slide place words) (or-why (lambda () (with-slide-look p slide place (and range words) range change))) "Choose a shape with words first."))
(define (slide-file-with-paint p chosen change)
  (define-values (slide place) (values (slide-selection-name chosen) (slide-selection-place chosen)))
  (cond [(not (and slide place)) "Choose something on the slide first."]
        [(paint/c change) (or-why (lambda () (with-slide-paint p slide place change)))]
        [else "Type a width from 0.25 to 1584 points."]))
(define (slide-file-with-link p chosen typed)
  (define-values (slide place words) (values (slide-selection-name chosen) (slide-selection-place chosen) (slide-selection-words chosen)))
  (if (and slide place words) (or-why (lambda () (with-slide-link p slide place words (slide-selection-range chosen) (and typed (typed-address typed))))) "Choose a shape with words first."))
(define (slide-selection-link chosen)
  (define shape (slide-selection-shape chosen))
  (define range (or (slide-selection-range chosen) '(0 . +inf.0)))
  (for*/first ([l (in-list (if shape (hash-ref (frame-attrs shape) 'looks '()) '()))] [s (in-list (paragraph-look-stretches l))]
               #:when (and (hash-ref (third s) 'link #f) (<= (first s) (cdr range)) (>= (second s) (car range))))
    (hash-ref (third s) 'link)))
(define (slide-file-with-picture p chosen bytes)
  (define-values (slide place shape) (values (slide-selection-name chosen) (slide-selection-place chosen) (slide-selection-shape chosen)))
  (cond
    [(not (and slide place shape (slide-selection-picture? chosen))) "Choose a picture on the slide first."]
    [else (with-extent bytes (lambda (upright extent) (with-slide-picture p slide place upright extent (frame-box shape))))]))
;; change: given the picture, standing upright, and how many pixels wide and high it is.
(define (with-extent bytes change)
  (define upright (picture-upright bytes))
  (define extent (and (bytes? upright) (or-why (lambda () (picture-extent upright)))))
  (cond [(string? upright) upright]
        [(string? extent) extent]
        [(not extent) "This file is not a picture that Rackmac can put on a slide: PNG, JPEG, GIF or BMP."]
        [else (or-why (lambda () (change upright extent)))]))
(define (slide-file-with-picture-added p slide bytes) (with-extent bytes (lambda (upright extent) (with-slide-thing p slide (list 'picture upright extent)))))
(define (slide-file-with-thing p slide thing)
  (if (new-thing/c thing) (or-why (lambda () (with-slide-thing p slide thing))) (format "A table has 1 to ~a rows and columns." most-cells)))
(define (about-thing chosen change)
  (define-values (slide thing) (values (slide-selection-name chosen) (slide-selection-thing chosen)))
  (if (and slide thing) (or-why (lambda () (change slide thing))) "Choose something on the slide first."))
(define (slide-file-without-thing p chosen) (about-thing chosen (lambda (slide thing) (without-slide-thing p slide thing))))
(define (slide-file-with-cut p chosen)
  (about-thing chosen (lambda (slide thing)
                        (if (slide-copy-possible? p slide thing) (without-slide-thing p slide thing) (raise-user-error "A diagram or an object of another program cannot be cut, as it could not be pasted again.")))))
(define (slide-file-with-thing-order p chosen to) (about-thing chosen (lambda (slide thing) (with-slide-thing-order p slide thing to))))
(define (slide-file-with-table p chosen change)
  (define-values (slide place) (values (slide-selection-name chosen) (slide-selection-place chosen)))
  (if (and slide (slide-selection-cell? chosen)) (or-why (lambda () (with-table-change p slide place change))) "Choose a cell of a table first."))
(struct copied-thing (file slide thing))
(define (slide-copied p chosen)
  (define-values (slide thing) (values (slide-selection-name chosen) (slide-selection-thing chosen)))
  (and slide thing (copied-thing p slide thing)))
(struct pasted (what)
  #:methods gen:presentable
  [(define (present-title x) (present-text x))
   (define (present-text x) (let ([what (pasted-what x)]) (cond [(string? what) what] [(picture? what) "A picture"] [else "What was copied"])))])
(define (slide-pasted what) (pasted what))
(define (slide-file-with-pasted p slide its)
  (define what (pasted-what its))
  (cond [(copied-thing? what) (or-why (lambda () (with-slide-copy p slide (copied-thing-file what) (copied-thing-slide what) (copied-thing-thing what))))]
        [(picture? what) (slide-file-with-picture-added p slide (write-picture what 'png))]
        [else (or-why (lambda ()
                        (define with-box (with-slide-thing p slide 'text-box))
                        (with-slide-words with-box slide (last-thing-place with-box slide) "" what)))]))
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

(struct slide-color (name code) #:transparent
  #:methods gen:presentable
  [(define (present-title c) (slide-color-name c))
   (define (present-text c) (slide-color-name c))])
(define colors
  (for/list ([c (in-list '(("Black" "#000000") ("White" "#ffffff") ("Gray" "#7f7f7f") ("Dark Red" "#c00000") ("Red" "#ff0000") ("Orange" "#ffc000") ("Yellow" "#ffff00") ("Light Green" "#92d050")
                           ("Green" "#00b050") ("Light Blue" "#00b0f0") ("Blue" "#0070c0") ("Dark Blue" "#002060") ("Purple" "#7030a0")))])
    (slide-color (car c) (cadr c))))
(define-presentation-type slide-color
  #:contract slide-color? #:noun "color" #:examples (list (car colors)) #:candidates (lambda (_ctx) colors)
  #:doc "A color for the words on a slide.")

(struct slide-paint (name code) #:transparent
  #:methods gen:presentable
  [(define (present-title c) (slide-paint-name c))
   (define (present-text c) (slide-paint-name c))])
(define paints (cons (slide-paint "None" 'none) (for/list ([c (in-list colors)]) (slide-paint (slide-color-name c) (slide-color-code c)))))
(define-presentation-type slide-paint
  #:contract slide-paint? #:noun "color" #:examples (list (cadr paints)) #:candidates (lambda (_ctx) paints)
  #:doc "A color for a shape on a slide or its line, or none.")

(struct slide-shape (name form) #:transparent
  #:methods gen:presentable
  [(define (present-title s) (slide-shape-name s))
   (define (present-text s) (slide-shape-name s))])
(define shapes
  (for/list ([s (in-list '(("Rectangle" shape . "rect") ("Rounded Rectangle" shape . "roundRect") ("Oval" shape . "ellipse") ("Triangle" shape . "triangle") ("Line" . line)
                           ("Right Arrow" shape . "rightArrow") ("Left Arrow" shape . "leftArrow") ("Star" shape . "star5") ("Speech Bubble" shape . "wedgeRoundRectCallout")))])
    (slide-shape (car s) (cdr s))))
(define-presentation-type slide-shape
  #:contract slide-shape? #:noun "shape" #:examples (list (car shapes)) #:candidates (lambda (_ctx) shapes)
  #:doc "A simple shape to put on a slide.")

;; ---- who has the keyboard ---------------------------------------------------------------------------

(define-element leaving-element
  #:properties (properties [on-leave void #:contract (takes/c (-> any))] [on-enter void #:contract (takes/c (-> any))]
                           [on-tab #f #:contract (or/c #f (takes/c (-> boolean? any/c)))])
  #:intrinsic (lambda (el) (intrinsic-size (car (element-children el))))
  #:layout (lambda (el c)
             (define inside (car (element-children el)))
             (define its (layout-child! inside c))
             (place-child! inside 0 0)
             its)
  #:on-event (lambda (el e)
               (when (eq? (event-type e) 'focus) (run-callback! el 'on-enter))
               (when (eq? (event-type e) 'blur) (call-soon (lambda () (unless (keyboard-in? el) (run-callback! el 'on-leave)))))
               (and (eq? (event-type e) 'key-down) (eq? (key-event-key e) 'tab) (member (event-mods e) '(() (shift)))
                    (property el 'on-tab) ((property el 'on-tab) (pair? (event-mods e))) #t))
  #:role 'group)
;; Also while a menu is open that was asked for there, or one of the menu bar's: what is chosen in it is about these words.
(define (keyboard-in? el)
  (define root (element-root-of el))
  (define all (element-descendants el))
  (define focused (and root (root-focused root)))
  (or (for/or ([e (in-list all)]) (has-state? e 'menu)) (and focused (or (memq focused all) (menu? focused)) #t)))
(define (leaving inside on-leave #:on-enter [on-enter void] #:grow [grow 0]) (leaving-element inside #:grow grow #:on-leave on-leave #:on-enter on-enter))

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

(define (slide-editor large #:words words #:hint [hint "Words on the slide"] #:on-change on-change #:on-selection [on-selection void] #:on-tab [on-tab (lambda (_back?) #f)] #:on-leave on-leave #:on-return [on-return void] #:grow [grow 1])
  (define shown? (signal #f))
  (define its-font (signal (font #:size 16)))
  ;; how the words look, as the slide was read last; what is typed since moves it along
  (define looks (signal '()))
  (define before "")
  (define (typed s)
    (signal-set! looks (looks-moved (signal-peek looks) before s))
    (set! before s)
    (on-change s))
  (define field (text-area words #:name hint #:font its-font #:on-change typed #:decorations (signal-map looks->source looks) #:on-selection (lambda (_from _to) (on-selection)) #:keys (hash 'escape on-leave) #:grow 1))
  (define holder (leaving-element field #:visible? shown? #:on-leave on-leave #:on-enter (lambda () (unless (signal-peek shown?) (call-soon on-return))) #:on-tab on-tab))
  (define el (stage large holder #:grow grow))
  (hash-set! (element-data el) 'field field)
  ;; not while the words are others than on the slide that was read
  (define (relook! frame)
    (define its (hash-ref (frame-attrs frame) 'words #f))
    (when (and its (string=? its (signal-peek words)))
      (set! before its)
      (signal-set! looks (append-map paragraph-look-stretches (hash-ref (frame-attrs frame) 'looks '())))))
  (hash-set! (element-data el) 'relook! relook!)
  (hash-set! (element-data el) 'show! (lambda (frame)
                          ;; the slide gets the keyboard back, unless the person has gone elsewhere with it
                          (when (and (not frame) (keyboard-in? holder)) (focus! large))
                          (when frame
                            (signal-set! its-font (font-of large el frame))
                            (relook! frame))
                          (signal-set! shown? (and frame #t))
                          (set-property! el 'where (and frame (frame-box frame)))
                          (when frame
                            (focus! field)
                            ;; not where the caret was when these same words were last open
                            (let ([end (string-length (signal-peek words))]) (text-view-select! field end end)))))
  el)
(define (slide-editor-range el)      ; selected backwards too, from the one that comes first
  (define-values (a b) (text-view-selection (hash-ref (element-data el) 'field)))
  (cons (min a b) (max a b)))
(define (slide-editor-select! el range) (text-view-select! (hash-ref (element-data el) 'field) (car range) (cdr range)))
;; The slide was read again: the words may look otherwise now.
(define (slide-editor-relook! el place)
  (define large (car (element-children el)))
  (define frame (shown-slide-shape (property large 'shown) (property large 'index) place))
  (when frame ((hash-ref (element-data el) 'relook!) frame)))
(define (looks->source looks)
  (define usual (if (pair? looks) (hash-ref (third (car looks)) 'size 18.0) 18.0))
  (define all
    (for/list ([l (in-list looks)])
      (define marks (third l))
      (list (first l) (second l)
            (text-style #:weight (and (hash-ref marks 'bold #f) 'bold) #:slant (and (hash-ref marks 'italic #f) 'italic) #:underline (and (hash-ref marks 'underline #f) 'line)
                        #:size (max 1/4 (min 4 (/ (hash-ref marks 'size usual) usual)))))))
  (lambda (_text from to) (for/list ([l (in-list all)] #:when (< (max from (first l)) (min to (second l)))) (style-range (max from (first l)) (min to (second l)) (third l)))))
;; Where the two differ is one stretch. What was typed looks like the letter before it.
(define (looks-moved looks old new)
  (define-values (n m) (values (string-length old) (string-length new)))
  (define same (let on ([i 0]) (if (and (< i n) (< i m) (char=? (string-ref old i) (string-ref new i))) (on (add1 i)) i)))
  (define after (let on ([i 0]) (if (and (< i (- (min n m) same)) (char=? (string-ref old (- n i 1)) (string-ref new (- m i 1)))) (on (add1 i)) i)))
  (define-values (cut by) (values (- n after) (- m n)))
  (define (moved at end?) (cond [(or (< at same) (and (= at same) (not end?))) at] [(>= at cut) (+ at by)] [else (if end? (- m after) same)]))
  (for*/list ([l (in-list looks)] [from (in-value (if (and (= (first l) same) (> same 0) (= cut same)) (+ same by) (moved (first l) #f)))] [to (in-value (moved (second l) #t))] #:when (< from to))
    (list from to (third l))))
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
