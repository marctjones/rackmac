#lang racket/base
;; `(require rackmac/pictures)` in a part with (view elements): a picture file as bytes (docs/PICTURES.md). Nothing here
;; reads or writes a file. Rally decodes PNG, JPEG, GIF, of which the first picture shows, and BMP; a photo is turned as its camera says. An SVG file is a drawing
;; (docs/SVG.md). The pictures part draws it.
;; What is done to a picture is a picture-change, beside the file's bytes.
(require racket/contract/base racket/math
         (only-in "../rackmac-svg/main.rkt" drawing-ending drawing-width looks-like-drawing?)
         (only-in "../rackmac-kernel/window.rkt" kernels-own) (only-in "../rackmac-elements/handed.rkt" provide-handed)
         (only-in "../rally/rally/draw.rkt" rect rect-h rect-w rect-x rect-y)
         (only-in "../rackmac-slides/main.rkt" [rect slides-rect] [rect-h slides-rect-h] [rect-w slides-rect-w] [rect-x slides-rect-x] [rect-y slides-rect-y])
         "color-choice.rkt" "drawing-file.rkt" "elsewhere.rkt" "picture-change.rkt" (rename-in "picture-frame.rkt" [grip-at frame-grip-at]) "picture-made.rkt" "picture-place.rkt" "shown-picture.rkt"
         (only-in "slide-frame.rkt" [box-dragged slides-box-dragged] [frame-grips slides-frame-grips] [grip-under slides-grip-under])
         "snap.rkt"
         (only-in "svg-paint.rkt" svg-picture-drawing)
         (only-in "../rackmac-svg/edit.rkt" thing-at thing-box thing-ends thing-movable? thing-form? thing-to-attach drawing-page))
(provide
 (all-from-out "drawing-file.rkt") (rename-out [slide-paint-type paint-type] [slide-paint-code paint-code])
 shown-picture? shown-picture-things? shown-picture-drawing shown-picture-width shown-picture-height most-pixels
 shown-picture-missing      ; what of a picture does not show, in words for the person
 svg-picture-drawing drawing-width
 fit-zoom held-zoom next-zoom start-of held-middle middle-about
 frame/c frame-grip-at frame-dragged
 frame-grips grip-under box-dragged snapped
 thing-at thing-box thing-ends thing-movable? thing-form? thing-to-attach drawing-page
 picture-change? no-change changed-size turned cropped resized
 (contract-out
  [picture-format (-> bytes? (or/c #f 'png 'jpeg 'gif 'bmp 'svg 'emf 'wmf 'tiff))]            ; by how the bytes begin
  [picture-extent (-> bytes? (or/c #f (cons/c exact-positive-integer? exact-positive-integer?)))]     ; width and height, at once, or #f
  ;; These take their time: for a derived, start-work or an encode. A string says why it cannot be shown, or written.
  [read-shown-picture (->* (bytes?) (picture-change?) (or/c string? shown-picture?))]
  [write-changed-picture (-> bytes? picture-change? (or/c string? bytes?))]
  [picture-writable? (-> bytes? boolean?)]))            ; whether it is in a format that can be written

;; Drawing may take a while: that is not held against the part, whose own time on the window's thread is short.
(provide-handed draw-shown!)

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
                                                             (if (looks-like-drawing? bytes) (read-shown bytes) (shown-of (changed-picture (read-whole bytes) change) #:missing (if (cut-off? bytes) '("the rest of it, as the file is cut off") '()))))))))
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

;; The frame of a chosen thing uses Rally's rect; slide-frame.rkt uses the slides library's.
(define (as-slides b) (slides-rect (rect-x b) (rect-y b) (rect-w b) (rect-h b)))
(define (as-rally b) (rect (slides-rect-x b) (slides-rect-y b) (slides-rect-w b) (slides-rect-h b)))
(define (frame-grips b near) (slides-frame-grips (as-slides b) near))
(define (grip-under b x y reach) (slides-grip-under (as-slides b) x y reach))
(define (box-dragged b sides dx dy #:ratio? [ratio? #f]) (as-rally (slides-box-dragged (as-slides b) sides dx dy #:ratio? ratio?)))
