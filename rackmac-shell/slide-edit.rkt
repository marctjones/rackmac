#lang racket/base
;; Changing the slides of a .pptx file, for the library rackmac/slides (docs/SLIDES.md): what each change makes of the file.
(require racket/contract/base racket/list
         (only-in "../rally/rally/draw.rkt" picture? write-picture)
         (only-in "../rackmac-kernel/command.rkt" context-value) (only-in "../rackmac-kernel/part/kernel.rkt" kind-value-data kind-value?)
         "../rackmac-kernel/presentation.rkt" (only-in "../rackmac-kernel/presentation-type.rkt" define-presentation-type)
         "../rackmac-slides/main.rkt" "../rackmac-pptx/edit.rkt" "../rackmac-pptx/file.rkt" "../rackmac-pptx/look.rkt" (only-in "../rackmac-pptx/main.rkt" movable-place movable? paragraph-look-stretches) "../rackmac-pptx/objects.rkt" "../rackmac-pptx/paint.rkt" "../rackmac-pptx/paste.rkt" "../rackmac-pptx/table-edit.rkt" "../rackmac-pptx/things.rkt" "color-choice.rkt" "photo.rkt" "typed-address.rkt" "shown-picture.rkt" "slide-growing.rkt" "slide-view.rkt")
(provide slide-paint-type slide-paint-code slide-color-type slide-color-code      ; an argument's, and what was picked: color-choice.rkt
         (contract-out
          ;; The file after a change, or why it cannot be made. slide: its name (shown-slide-name). place: of the shape, or #f for the notes. old: the words there.
          ;; above: where in the new words the line begins that a person pressed Return at the start of, if that is what they did. A text box grows with its words.
          [slide-file-with-words (->* (presentation? string? (or/c #f list?) string? string?) (#:above (or/c #f exact-nonnegative-integer?)) (or/c string? presentation?))]
          [slide-file-words (-> presentation? string? list? (or/c #f string?))]          ; those that are there now, or #f
          ;; Another picture there, from a file's bytes; and a thing in another place or as large as that, both as #:on-box of a slide-view gives them.
          [slide-file-with-picture (-> presentation? any/c bytes? (or/c string? presentation?))]      ; chosen: a slide-selection
          ;; How the chosen words look: change as look-change/c has it (rackmac-pptx/look.rkt), such as 'bold or (cons 'size 24).
          [slide-file-with-look (-> presentation? any/c look-change/c (or/c string? presentation?))]
          [slide-file-with-paint (-> presentation? any/c paint/c (or/c string? presentation?))]                  ; the fill or the line of what is chosen
          ;; The chosen words a link to an address, as a person types it, or with #f no longer one.
          [slide-file-with-link (-> presentation? any/c (or/c #f string?) (or/c string? presentation?))]
          [slide-selection-target (-> any/c (or/c #f (cons/c (or/c string? symbol? list?) string?)))]
          [slide-selection-link (-> any/c (or/c #f string?))]   ; the address of the link that something is chosen of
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
          [slide-thing-moved (-> movable? (or/c rect? (list/c real? real? real? real?)) any/c)]         ; the thing and its new box as one value, which a command can be given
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
;; ---- the file ---------------------------------------------------------------------------------------

(define (or-why make) (with-handlers ([exn:fail:user? exn-message]) (make)))
(define slide-file-words slide-words)
(define (slide-file-with-words p slide place old new #:above [above #f])
  (or-why (lambda () (if place (with-grown-box p (with-slide-words p slide place old new #:above above) slide place) (with-slide-notes p slide old new)))))
(struct thing-moved (thing box) #:transparent
  #:methods gen:presentable
  [(define (present-title m) (let ([b (thing-moved-box m)]) (format "to ~a, ~a" (round (rect-x b)) (round (rect-y b)))))
   (define (present-text m) (present-title m))])
(define (slide-thing-moved m box) (thing-moved m (if (list? box) (slide-box (first box) (second box) (third box) (fourth box)) box)))
(define (slide-file-with-box p slide moved)
  (define thing (thing-moved-thing moved))
  (or-why (lambda () (with-grown-box p (with-slide-box p slide thing (thing-moved-box moved)) slide (movable-place thing)))))
(define (slide-file-with-look p chosen change)
  (define range (slide-selection-range chosen))
  (define-values (slide place words) (values (slide-selection-name chosen) (slide-selection-place chosen) (slide-selection-words chosen)))
  (if (and slide place words) (or-why (lambda () (with-grown-box p (with-slide-look p slide place (and range words) range change) slide place))) "Choose a shape with words first."))
(define (slide-file-with-paint p chosen change)
  (define-values (slide place) (values (slide-selection-name chosen) (slide-selection-place chosen)))
  (cond [(not (and slide place)) "Choose something on the slide first."]
        [(paint/c change) (or-why (lambda () (with-slide-paint p slide place change)))]
        [else "Type a width from 0.25 to 1584 points."]))
(define (slide-file-with-link p chosen typed)
  (define-values (slide place words) (values (slide-selection-name chosen) (slide-selection-place chosen) (slide-selection-words chosen)))
  (if (and slide place words) (or-why (lambda () (with-slide-link p slide place words (slide-selection-range chosen) (and typed (typed-address typed))))) "Choose a shape with words first."))
(define (link-stretch chosen [keys '(link)])
  (define shape (slide-selection-shape chosen))
  (define range (or (slide-selection-range chosen) '(0 . +inf.0)))
  (for*/first ([l (in-list (if shape (hash-ref (frame-attrs shape) 'looks '()) '()))] [s (in-list (paragraph-look-stretches l))]
               #:when (and (ormap (lambda (k) (hash-ref (third s) k #f)) keys) (<= (first s) (cdr range)) (>= (second s) (car range))))
    s))
(define (slide-selection-link chosen) (let ([s (link-stretch chosen)]) (and s (hash-ref (third s) 'link))))
;; The link that Open Link is about, that of the words or else of the shape: (cons where words), or #f.
(define (slide-selection-target chosen)
  (define-values (shape s words) (values (slide-selection-shape chosen) (link-stretch chosen '(link slide-link)) (or (slide-selection-words chosen) "")))
  (cond [(and s (<= (second s) (string-length words))) (cons (or (hash-ref (third s) 'link #f) (hash-ref (third s) 'slide-link)) (substring words (first s) (second s)))]
        [(and shape (hash-ref (frame-attrs shape) 'link #f)) => (lambda (to) (cons to ""))]
        [else #f]))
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
                        (define place (last-thing-place with-box slide))
                        (with-grown-box with-box (with-slide-words with-box slide place "" what) slide place)))]))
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

