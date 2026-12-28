#lang rackmac/part
;; Changing the slides of a .pptx file (docs/SLIDES.md): what each change makes of the file. Each gives the file after it, or in words for the person why it cannot be made.
;; slide: its name in the file (shown-slide-name). chosen: a slide-selection (shown.rkt). place: of a shape, or #f for the notes.
(require racket/list rackmac/documents rackmac/elements rackmac/shell rackmac/slides "growing.rkt" "shown.rkt")
(provide slide-file-with-words slide-file-with-box slide-thing-moved slide-file-with-look slide-file-with-paint slide-file-with-link slide-selection-link slide-selection-target
         slide-file-with-picture slide-file-with-picture-added slide-file-with-thing slide-file-without-thing slide-file-with-cut slide-file-with-thing-order slide-file-with-table
         slide-copied slide-pasted slide-file-with-pasted slide-file-with-moved slide-file-with-copied slide-file-without slide-file-with-added slide-file-place
         slide-layout-type slide-shape-type slide-shape-form)

;; old: the words there. above: where in the new words the line begins that a person pressed Return at the start of, if that is what they did. A text box grows with its words.
(define (slide-file-with-words p slide place old new #:above [above #f])
  (or-why (lambda () (if place (with-grown-box p (with-slide-words p slide place old new #:above above) slide place) (with-slide-notes p slide old new)))))
;; What a drag gave another box, as a value that a command can be given.
(struct thing-moved (thing box))
(define (slide-thing-moved m box) (let ([to (format "to ~a, ~a" (round (first box)) (round (second box)))]) (chosen-value to to (thing-moved m box))))
(define (slide-file-with-box p slide value)
  (define moved (chosen-value-data value thing-moved?))
  (cond [moved
         (define thing (thing-moved-thing moved))
         (or-why (lambda () (with-grown-box p (with-slide-box p slide thing (thing-moved-box moved)) slide (movable-place thing))))]
        [else "The slides have changed since. Try it again."]))
(define (slide-file-with-look p chosen change)
  (define range (slide-selection-range chosen))
  (define-values (slide place words) (values (slide-selection-name chosen) (slide-selection-place chosen) (slide-selection-words chosen)))
  (if (and slide place words) (or-why (lambda () (with-grown-box p (with-slide-look p slide place (and range words) range change) slide place))) "Choose a shape with words first."))
(define (slide-file-with-paint p chosen change)
  (define-values (slide place) (values (slide-selection-name chosen) (slide-selection-place chosen)))
  (cond [(not (and slide place)) "Choose something on the slide first."]
        [(slide-paint-change? change) (or-why (lambda () (with-slide-paint p slide place change)))]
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
    [else (with-extent bytes (lambda (upright extent) (with-slide-picture p slide place upright extent (frame-box-list shape))))]))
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
  (if (slide-thing-to-add? thing) (or-why (lambda () (with-slide-thing p slide thing))) (format "A table has 1 to ~a rows and columns." most-table-cells)))
(define (about-thing chosen change)
  (define-values (slide thing) (values (slide-selection-name chosen) (slide-selection-thing chosen)))
  (if (and slide thing) (or-why (lambda () (change slide thing))) "Choose something on the slide first."))
(define (slide-file-without-thing p chosen) (about-thing chosen (lambda (slide thing) (without-slide-thing p slide thing))))
(define (slide-file-with-cut p chosen)
  (about-thing chosen (lambda (slide thing)
                        (if (slide-copy-possible? p slide thing) (without-slide-thing p slide thing) "A diagram or an object of another program cannot be cut, as it could not be pasted again."))))
(define (slide-file-with-thing-order p chosen to) (about-thing chosen (lambda (slide thing) (with-slide-thing-order p slide thing to))))
(define (slide-file-with-table p chosen change)
  (define-values (slide place) (values (slide-selection-name chosen) (slide-selection-place chosen)))
  (if (and slide (slide-selection-cell? chosen)) (or-why (lambda () (with-table-change p slide place change))) "Choose a cell of a table first."))
(struct copied-thing (file slide thing))
(define (slide-copied p chosen)
  (define-values (slide thing) (values (slide-selection-name chosen) (slide-selection-thing chosen)))
  (and slide thing (copied-thing p slide thing)))
(define (slide-pasted what)
  (define title (cond [(string? what) "Words"] [(picture? what) "A picture"] [else "What was copied"]))
  (chosen-value title (if (string? what) what title) what))
(define (can-be-pasted? v) (or (copied-thing? v) (string? v) (picture? v)))
(define (slide-file-with-pasted p slide its)
  (define what (chosen-value-data its can-be-pasted?))
  (cond [(not what) "What was copied cannot be put on a slide."]
        [(copied-thing? what) (or-why (lambda () (with-slide-copy p slide (copied-thing-file what) (copied-thing-slide what) (copied-thing-thing what))))]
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
     (define its (if layout (cond [(assoc layout (offered-layouts p)) => cdr] [else #f]) (let ([l (layout-after p after)]) (and l (file-layout-part l)))))
     (cond [its (with-slide-added p its after)]
           [layout "This presentation has no layout of that name."]
           [else "This presentation has no layouts to make a slide from."]))))
(define (slide-file-place p slide) (index-of (slide-file-names p) slide))

;; The layouts by the names that the person sees, each with what it is in the file. Two masters may each have one of the same name.
(define (offered-layouts p)
  (define-values (all _counts)
    (for/fold ([all '()] [counts (hash)]) ([l (in-list (slide-file-layouts p))])
      (define name (file-layout-name l))
      (define n (add1 (hash-ref counts name 0)))
      (values (cons (cons (if (= n 1) name (format "~a (~a)" name n)) (file-layout-part l)) all) (hash-set counts name n))))
  (reverse all))
(define slide-layout-type
  (one-of-type "layout" (lambda (ctx)
                          (define value (context-value ctx))
                          (if (and (kind-value? value) (slide-file? (kind-value-data value))) (map car (offered-layouts (kind-value-data value))) '()))))

;; The simple shapes, by the names that the person sees.
(define shapes
  '(("Rectangle" shape . "rect") ("Rounded Rectangle" shape . "roundRect") ("Oval" shape . "ellipse") ("Triangle" shape . "triangle") ("Line" . line)
    ("Right Arrow" shape . "rightArrow") ("Left Arrow" shape . "leftArrow") ("Star" shape . "star5") ("Speech Bubble" shape . "wedgeRoundRectCallout")))
(define slide-shape-type (one-of-type "shape" (map car shapes)))
(define (slide-shape-form name) (cdr (assoc name shapes)))
