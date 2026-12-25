#lang racket/base
;; `(require rackmac/pictures)` in a part with (view elements): a picture file as bytes, and the element that shows one (docs/PICTURES.md). Nothing here
;; reads or writes a file. Rally decodes PNG, JPEG, GIF, of which the first picture shows, and BMP; a photo is turned as its camera says. An SVG file is a drawing
;; (docs/SVG.md), and the things in it can be chosen and changed: drawing-file.rkt, drawing-hold.rkt.
;; What is done to a picture is a picture-change, beside the file's bytes.
(require racket/contract/base racket/match racket/math
         (only-in "../rally/rally/main.rkt" set-property!)
         "../rally/rally/element.rkt"
         (only-in "../rackmac-svg/main.rkt" drawing-ending drawing-width looks-like-drawing?) (only-in "../rally/rally/draw.rkt" call-with-clip fill-rect! gfx-backing-scale size stroke-rect!)
         (only-in "../rally/rally/element.rkt" define-element edit-event? element-data element-size event-mods event-type event-x event-y has-state? invalidate! key-event-key key-event?
                  pointer-event-button pointer-event-clicks pointer-event? properties property run-callback! shortcut? size-h size-w takes/c wheel-event-dx
                  wheel-event-dy wheel-event? wheel-step)
         (only-in "../rackmac-elements/handed.rkt" provide-handed) (only-in "../rackmac-kernel/window.rkt" kernels-own)
         "color-choice.rkt" "drawing-file.rkt" "drawing-hold.rkt" "elsewhere.rkt" "picture-change.rkt" "picture-frame.rkt" "picture-made.rkt" "picture-place.rkt" "shown-picture.rkt" (only-in "svg-paint.rkt" svg-picture-drawing) (only-in "workspace.rkt" do-in-focus!))
(provide
 (all-from-out "drawing-file.rkt") (rename-out [slide-paint-type paint-type] [slide-paint-code paint-code]) things-chosen things-choose! things-told!
 shown-picture? shown-picture-things? shown-picture-width shown-picture-height most-pixels
 shown-picture-missing      ; what of a drawing does not show, in words for the person
 picture-change? no-change changed-size turned cropped resized
 (contract-out
  [picture-format (-> bytes? (or/c #f 'png 'jpeg 'gif 'bmp 'svg 'emf 'wmf))]            ; by how the bytes begin
  [picture-extent (-> bytes? (or/c #f (cons/c exact-positive-integer? exact-positive-integer?)))]     ; width and height, at once, or #f
  ;; These take their time: for a derived, start-work or an encode. A string says why it cannot be shown, or written.
  [read-shown-picture (->* (bytes?) (picture-change?) (or/c string? shown-picture?))]
  [write-changed-picture (-> bytes? picture-change? (or/c string? bytes?))]
  [picture-writable? (-> bytes? boolean?)]                                    ; whether it is in a format that can be written
  [picture-view-show! (-> picture-view? shown-picture? things? void?)]          ; the same drawing as it is now
  [picture-view-size (-> picture-view? (or/c 'fit real?))]
  [picture-view-frame (-> picture-view? (or/c #f frame/c))]))
;; (picture-view shown #:name string #:on-zoom (lambda (zoom) any) #:on-frame (lambda (frame) any) #:on-accept (lambda () any)) -> the element.
;; For a drawing also #:things, what drawing-things gave, with #:on-choose (lambda (places) any), #:on-put (lambda (places froms tos) any) when the chosen ones were
;; moved or made another size, for things-with-put, and #:on-words and #:on-delete (lambda () any), that the words of the one are to be changed or they are to go.
;; zoom: 'fit, or how large each of its pixels is.
;; (picture-view-frame! element on?): puts a frame round all of the picture, for the person to make smaller, or takes it away. on-frame is told of each change
;; to it, with x, y, width and height, or #f when it is gone, as after Escape; on-accept, that Enter was pressed.
;; (picture-view-zoom! element zoom): 'fit, a number, or 'in or 'out for a step.
;; The provide-handed is at the end.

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
                                                             (if (looks-like-drawing? bytes) (read-shown bytes) (shown-of (changed-picture (read-whole bytes) change))))))))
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
                               (define made (elsewhere 'write-picture #:parallel? #f (lambda () (changed-file bytes format change))))
                               (when (bytes? made) (hash-set! written bytes (cons change made)))
                               made])]
                       [else "Rackmac can save changes to PNG and JPEG pictures only."]))))

;; ---- the element ------------------------------------------------------------------------------------

;; What the person did to it is in its data: zoom, and x and y, the point of the picture in the middle. held: where a drag was last.
;; Whether what is in it may be chosen: not when it has so much in it that it is kept as pixels.
(define (shown-picture-things? p) (and (shown-picture-drawing p) #t))
(define (picture-view-show! el p v)
  (set-property! el 'shown p)
  (set-property! el 'things v)
  (things-read! el))
(define (its el key default) (hash-ref (element-data el) key default))
(define (put! el key v) (hash-set! (element-data el) key v))
(define (picture-view-size el) (its el 'zoom 'fit))

(define (extents el) (let ([p (property el 'shown)]) (values (shown-picture-width p) (shown-picture-height p))))
(define (room el) (let ([s (element-size el)]) (values (size-w s) (size-h s))))
(define (fitting el w h) (let-values ([(wide high) (extents el)]) (fit-zoom wide high w h (and (shown-picture-drawing (property el 'shown)) #t))))
(define (zoom-in-room el w h) (let ([z (picture-view-size el)]) (if (eq? z 'fit) (fitting el w h) z)))
(define (middle el) (let-values ([(wide high) (extents el)]) (values (its el 'x (/ wide 2)) (its el 'y (/ high 2)))))

(define (paint el g w h)
  (define p (property el 'shown))
  (when (and p (positive? w) (positive? h))
    (define-values (wide high) (extents el))
    (define-values (mx my) (middle el))
    (define zoom (zoom-in-room el w h))
    (define scale (gfx-backing-scale g))
    (define (whole v) (/ (round (* v scale)) scale))
    (define-values (x y) (values (whole (start-of mx wide zoom w)) (whole (start-of my high zoom h))))
    (define-values (its-w its-h) (values (* zoom wide) (* zoom high)))
    (call-with-clip g 0 0 w h
      (lambda ()
        ;; what can be seen through is on white, as on paper, whatever the window's colours are
        (define-values (left top) (values (max 0 x) (max 0 y)))
        (fill-rect! g "#ffffff" left top (max 0 (- (min w (+ x its-w)) left)) (max 0 (- (min h (+ y its-h)) top)))
        (draw-shown! g p x y its-w its-h)
        (define frame (picture-view-frame el))
        (when frame (paint-frame g frame zoom whole x y its-w its-h))
        (paint-chosen-things g el (drawing-at el))))))
;; Where the drawing is in the pane, as drawing-hold.rkt has it.
(define (drawing-at el)
  (define-values (w h) (room el))
  (define-values (wide high) (extents el))
  (define-values (mx my) (middle el))
  (define zoom (zoom-in-room el w h))
  (define d (shown-picture-drawing (property el 'shown)))
  (list (start-of mx wide zoom w) (start-of my high zoom h) (if d (/ (* zoom wide) (drawing-width (svg-picture-drawing d))) 1)))

;; What goes is dark. The lines and the eight places to take hold of are white in black, so that they show on any picture.
(define grip-size 8)
(define (paint-frame g frame zoom whole x y its-w its-h)
  (match-define (list fx fy fw fh) frame)
  (define-values (left top) (values (+ x (whole (* zoom fx))) (+ y (whole (* zoom fy)))))
  (define-values (w h) (values (whole (* zoom fw)) (whole (* zoom fh))))
  (define-values (right bottom) (values (+ left w) (+ top h)))
  (define (dark from-x from-y to-x to-y) (fill-rect! g "#90000000" from-x from-y (max 0 (- to-x from-x)) (max 0 (- to-y from-y))))
  (dark x y (+ x its-w) top)
  (dark x bottom (+ x its-w) (+ y its-h))
  (dark x top left bottom)
  (dark right top (+ x its-w) bottom)
  (stroke-rect! g "#000000" 3 left top w h)
  (stroke-rect! g "#ffffff" 1 left top w h)
  (for* ([across '(0 1/2 1)] [down '(0 1/2 1)] #:unless (= across down 1/2))
    (define-values (at-x at-y) (values (- (+ left (* across w)) (/ grip-size 2)) (- (+ top (* down h)) (/ grip-size 2))))
    (fill-rect! g "#ffffff" at-x at-y grip-size grip-size)
    (stroke-rect! g "#000000" 1 at-x at-y grip-size grip-size)))

;; at-x, at-y: the point of the pane that stays where it is.
(define (zoom-to! el new [at-x #f] [at-y #f])
  (define-values (w h) (room el))
  (cond
    [(eq? new 'fit) (put! el 'zoom 'fit)]
    [else
     (define-values (wide high) (extents el))
     (define-values (mx my) (middle el))
     (define old (zoom-in-room el w h))
     (define zoom (held-zoom new (fitting el w h)))
     (put! el 'x (middle-about mx wide old zoom w (or at-x (/ w 2))))
     (put! el 'y (middle-about my high old zoom h (or at-y (/ h 2))))
     (put! el 'zoom zoom)])
  (invalidate! el '(paint))
  (run-callback! el 'on-zoom (picture-view-size el)))
(define (picture-view-zoom! el to)
  (define-values (w h) (room el))
  (zoom-to! el (case to [(in out) (next-zoom (zoom-in-room el w h) (eq? to 'in))] [else to])))

;; ---- the frame --------------------------------------------------------------------------------------

;; frame: as in picture-frame.rkt. held-frame: while it is dragged, where that began, what is held and the frame as it was.
(define (picture-view-frame el) (its el 'frame #f))
(define (set-frame! el frame)
  (unless (equal? frame (picture-view-frame el))
    (put! el 'frame frame)
    (invalidate! el '(paint))
    (run-callback! el 'on-frame frame)))
(define (picture-view-frame! el on?)
  (define-values (wide high) (extents el))
  (put! el 'held-frame #f)
  (set-frame! el (and on? (list 0 0 wide high))))

(define grip-reach 10)
(define (grip-under el x y)
  (define-values (w h) (room el))
  (define-values (wide high) (extents el))
  (define-values (mx my) (middle el))
  (define zoom (zoom-in-room el w h))
  (grip-at (picture-view-frame el) (/ (- x (start-of mx wide zoom w)) zoom) (/ (- y (start-of my high zoom h)) zoom) (/ grip-reach zoom)))
(define (drag-frame! el from grip dx dy)      ; dx, dy: pixels of the pane
  (define-values (w h) (room el))
  (define-values (wide high) (extents el))
  (define zoom (zoom-in-room el w h))
  (set-frame! el (frame-dragged from grip (/ dx zoom) (/ dy zoom) wide high)))
(define (frame-cursor el x y)
  (define grip (grip-under el x y))
  (cond [(not grip) #f]
        [(eq? grip 'all) (if (has-state? el 'pressed) 'grabbing 'grab)]
        [(pair? (cdr grip)) 'crosshair]
        [(memq (car grip) '(left right)) 'col-resize]
        [else 'row-resize]))
;; The arrows move it, and with Shift its right and lower side: as far as shows, and at least a pixel.
(define frame-step 8)
(define (on-frame-key el key mods)
  (define frame (picture-view-frame el))
  (define-values (w h) (room el))
  (define step (max frame-step (zoom-in-room el w h)))
  (define (go dx dy sides) (drag-frame! el frame (if (null? mods) 'all sides) dx dy) #t)
  (cond
    [(member mods '(() (shift)))
     (case key
       [(left) (go (- step) 0 '(right))] [(right) (go step 0 '(right))]
       [(up) (go 0 (- step) '(bottom))] [(down) (go 0 step '(bottom))]
       [(enter) (run-callback! el 'on-accept) #t]
       [(escape) (picture-view-frame! el #f) #t]
       [else #f])]
    [else #f]))

;; By so many pixels of the pane. Whether it moved.
(define (move! el dx dy)
  (define-values (w h) (room el))
  (define-values (wide high) (extents el))
  (define-values (mx my) (middle el))
  (define zoom (zoom-in-room el w h))
  (define-values (from-x from-y) (values (held-middle mx wide zoom w) (held-middle my high zoom h)))
  (define-values (x y) (values (held-middle (+ from-x (/ dx zoom)) wide zoom w) (held-middle (+ from-y (/ dy zoom)) high zoom h)))
  (put! el 'x x)
  (put! el 'y y)
  (define moved? (not (and (= x from-x) (= y from-y))))
  (when moved? (invalidate! el '(paint)))
  moved?)
(define (room-to-move el)
  (define-values (w h) (room el))
  (define-values (wide high) (extents el))
  (define zoom (zoom-in-room el w h))
  (append (if (> (* zoom wide) w) '(x) '()) (if (> (* zoom high) h) '(y) '())))

(define key-step 40)
(define (on-key el key)
  (case key
    [(left) (move! el (- key-step) 0)] [(right) (move! el key-step 0)]
    [(up) (move! el 0 (- key-step))] [(down) (move! el 0 key-step)]
    [else #f]))
(define (on-event el e)
  (cond
    [(not (property el 'shown)) #f]
    [(edit-event? e) (and (eq? (event-type e) 'select-all) (property el 'things) (begin (things-choose-all! el) #t))]
    [(and (property el 'things) (thing-event el e (drawing-at el) (pair? (room-to-move el)))) #t]
    [(zoom-behavior el e (lambda (by) (let-values ([(w h) (room el)]) (zoom-to! el (* by (zoom-in-room el w h)) (event-x e) (event-y e))))) #t]
    [(wheel-event? e) (move! el (* wheel-step (wheel-event-dx e)) (* wheel-step (wheel-event-dy e)))]
    [(and (key-event? e) (picture-view-frame el)) (and (eq? (event-type e) 'key-down) (on-frame-key el (key-event-key e) (event-mods e)))]
    ;; as the menu does them, where that does not get the keys first
    [(and (key-event? e) (shortcut? e) (property el 'things))
     (and (eq? (event-type e) 'key-down) (case (key-event-key e) [(#\c) (do-in-focus! 'copy)] [(#\x) (do-in-focus! 'cut)] [(#\v) (do-in-focus! 'paste)] [else #f]))]
    [(key-event? e) (and (eq? (event-type e) 'key-down) (null? (event-mods e)) (on-key el (key-event-key e)))]
    [(pointer-event? e)
     (case (event-type e)
       [(pointer-down)
        (and (eq? (pointer-event-button e) 'left)
             (let ([framed? (and (picture-view-frame el) #t)])
               (put! el 'held (cons (event-x e) (event-y e)))
               (define grip (and framed? (grip-under el (event-x e) (event-y e))))
               (put! el 'held-frame (and grip (list (event-x e) (event-y e) grip (picture-view-frame el))))
               ;; twice: between all of it and its own size, there
               (when (and (= (pointer-event-clicks e) 2) (not framed?))
                 (if (eq? (picture-view-size el) 'fit) (zoom-to! el 1 (event-x e) (event-y e)) (zoom-to! el 'fit)))
               #t))]
       [(pointer-move)
        (define held (its el 'held #f))
        (and held (has-state? el 'pressed)
             (match (its el 'held-frame #f)
               [(list x y grip from) (drag-frame! el from grip (- (event-x e) x) (- (event-y e) y)) #t]
               [_ (put! el 'held (cons (event-x e) (event-y e)))
                  (move! el (- (car held) (event-x e)) (- (cdr held) (event-y e)))
                  #t]))]
       [(pointer-up) (put! el 'held #f) (put! el 'held-frame #f) #f]
       ;; so that a right click opens the document's menu
       [else #f])]
    [else #f]))

(define-element picture-view
  #:keeps '(zoom x y chosen)
  #:properties (properties [shown #f paint accessibility #:contract (or/c #f shown-picture?)]
                           [on-zoom #f #:contract (or/c #f (takes/c (-> (or/c 'fit real?) any)))]
                           [on-frame #f #:contract (or/c #f (takes/c (-> (or/c #f frame/c) any)))]
                           [on-accept #f #:contract (or/c #f (takes/c (-> any)))]
                           [things #f #:contract (or/c #f things?)]
                           [on-choose #f #:contract (or/c #f (takes/c (-> list? any)))]
                           [on-put #f #:contract (or/c #f (takes/c (-> list? list? list? any)))]
                           [on-words #f #:contract (or/c #f (takes/c (-> any)))]
                           [on-delete #f #:contract (or/c #f (takes/c (-> any)))])
  #:content 'shown
  #:intrinsic (lambda (_el) (size 60 60))      ; it takes the room it is given
  #:paint paint
  #:hit (lambda (_el _x _y) #t)
  #:on-event on-event
  #:pans (lambda (el) (if (property el 'shown) (room-to-move el) '()))
  #:cursor (lambda (el x y)
             (and (property el 'shown)
                  (or (and (picture-view-frame el) (frame-cursor el x y))
                      (and (property el 'things) (thing-cursor el x y (drawing-at el)))
                      (and (pair? (room-to-move el)) (if (has-state? el 'pressed) 'grabbing 'grab)))))
  #:focusable? #t
  #:edits (lambda (el) (let ([v (property el 'things)]) (if v (hasheq 'select-all (pair? (things-places v))) (hasheq))))
  #:role 'image)
(provide picture-view?)
(provide-handed picture-view picture-view-frame! picture-view-zoom!)
