#lang racket/base
;; `(require rackmac/pictures)` in a part with (view elements): a picture file as bytes (docs/PICTURES.md). Nothing here
;; reads or writes a file. Rally decodes PNG, JPEG, GIF, of which the first picture shows, and BMP; a photo is turned as its camera says. An SVG file is a drawing
;; (docs/SVG.md). What is done to a picture is a picture-change, beside the file's bytes. All of it takes bytes and values and gives others, and draws where it is told to. How a
;; picture shows, what is chosen in it and what a command does to it are the pictures part's (rackmac-parts/pictures), whose code runs as that part.
(require racket/contract/base
         (only-in "../rackmac-kernel/window.rkt" kernels-own) (only-in "../rackmac-elements/handed.rkt" provide-handed)
         "box-grips.rkt" "color-choice.rkt" "elsewhere.rkt" "late.rkt" "picture-change.rkt" "picture-made.rkt" "shown-picture.rkt")
(require-late "../rackmac-svg/main.rkt" drawing-ending drawing-width)
(require-late "svg-paint.rkt" svg-picture-drawing)
(require-late "../rackmac-svg/edit.rkt" thing-at thing-box thing-ends thing-movable? thing-form? thing-to-attach drawing-page)
(require-late "drawing-file.rkt"
              things? same-things? things-places thing-kind thing-words things-with-color things-with-words things-without-all things-with-added thing-holds-words?
              thing-size things-with-size things-with-alignment things-with-order things-grouped things-ungrouped thing-group? things-connected things-with-pasted
              things-with-moves things-with-page-fitted things-bytes empty-drawing bytes-difference bytes-with-difference drawing-things
              drawing-picture)
(provide
 things? same-things? things-places thing-kind thing-words things-with-color things-with-words things-without-all things-with-added thing-holds-words?
 thing-size things-with-size things-with-alignment things-with-order things-grouped things-ungrouped thing-group? things-connected things-with-pasted
 things-with-moves things-with-page-fitted things-bytes empty-drawing bytes-difference bytes-with-difference drawing-things
 (rename-out [slide-paint-type paint-type] [slide-paint-code paint-code])
 shown-picture? shown-picture-things? shown-picture-drawing shown-picture-width shown-picture-height most-pixels
 shown-picture-missing      ; what of a picture does not show, in words for the person
 svg-picture-drawing drawing-width
 frame-grips grip-under box-dragged
 thing-at thing-box thing-ends thing-movable? thing-form? thing-to-attach drawing-page
 (struct-out picture-change) no-change
 (contract-out
  [picture-format (-> bytes? (or/c #f 'png 'jpeg 'gif 'bmp 'svg 'emf 'wmf 'tiff))]            ; by how the bytes begin
  [picture-extent (-> bytes? (or/c #f (cons/c exact-positive-integer? exact-positive-integer?)))]     ; width and height, at once, or #f
  ;; These take their time: for a derived, start-work or an encode. A string says why it cannot be shown, or written.
  [read-shown-picture (->* (bytes?) (picture-change?) (or/c string? shown-picture?))]
  [write-changed-picture (-> bytes? picture-change? (or/c string? bytes?))]
  [picture-writable? (-> bytes? boolean?)]))            ; whether it is in a format that can be written

;; Drawing may take a while: that is not held against the part, whose own time on the window's thread is short.
(provide-handed draw-shown! drawing-picture)

(define (picture-format bs)
  (cond [(regexp-match? #rx#"^\211PNG\r\n\32\n" bs) 'png]
        [(regexp-match? #rx#"^\377\330\377" bs) 'jpeg]
        [(regexp-match? #rx#"^GIF8[79]a" bs) 'gif]
        [(regexp-match? #rx#"^BM" bs) 'bmp]
        [(drawing-ending bs) => string->symbol]
        [else #f]))

;; ---- reading ----------------------------------------------------------------------------------------

(define (picture-writable? bytes) (and (memq (picture-format bytes) '(png jpeg)) #t))
(define read-shown-picture
  (kernels-own (lambda (bytes [change no-change])
                 (elsewhere 'read-picture #:parallel? #f (lambda ()
                                                             (picture-extent bytes)      ; so that no command has to look
                                                             (if (drawing-file? bytes) (read-shown bytes) (shown-of (changed-picture (read-whole bytes) change) #:missing (if (cut-off? bytes) '("the rest of it, as the file is cut off") '()))))))))
;; What was written last for each file that is open, with its change: a large PNG takes seconds, and Save comes after the copy of the unsaved work, which is the same.
(define written (make-weak-hasheq))
(define write-changed-picture
  (kernels-own (lambda (bytes change)
                 (define format (picture-format bytes))
                 (cond [(equal? change no-change) bytes]
                       [(memq format '(png jpeg))
                        (define last (hash-ref written bytes #f))
                        (cond [(and last (equal? (car last) change)) (cdr last)]
                              [else
                               (define made (elsewhere 'write-picture #:parallel? #f (lambda () (changed-file bytes format change #:facts? #t))))
                               (when (bytes? made) (hash-set! written bytes (cons change made)))
                               made])]
                       [else "Rackmac can save changes to PNG and JPEG pictures only."]))))

;; Whether what is in it may be chosen: not when it has so much in it that it is kept as pixels.
(define (shown-picture-things? p) (and (shown-picture-drawing p) #t))
