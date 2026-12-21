#lang racket/base
;; The slide viewer, present mode and the presenter view (rackmac#740), on Rally (no racket/gui).
;;
;; A deck is edited as text (owner decision D5): the note stays open in its editor, and Show Slides
;; opens a window beside it that follows the text as it changes. The window is a sorter (a column of
;; thumbnails: click one to show it; Alt-Up and Alt-Down move the shown slide, written back into the
;; text as one undoable change through the deck's lens) and the slide itself.
;;
;; Present opens the slide alone in a window of its own, and the presenter view in another: the
;; current slide, the next one, the speaker notes, the slide count and a timer. Both follow one show
;; (show.rkt), so a key in either moves both. Keys: Right, Down, Space, Page Down, Return: next build
;; or slide; Left, Up, Page Up, Backspace: back; Home, End; B: black screen; Escape: stop presenting.
;; With two displays or more, the slide fills the second (the projector) and the presenter view the
;; main one (the laptop's), through Rally's screens and window-set-fullscreen!. With one display the
;; slide fills it and the presenter view is an ordinary window behind it.
;;
;; All drawing is render.rkt's draw-slide! through rally/gfx.rkt; the windows are one Rally canvas each.
(require racket/list racket/match racket/string racket/contract/base
         (only-in racket/class send)
         (only-in racket/path path-only)
         (only-in racket/draw make-font make-color)
         (only-in "../../api.rkt" message current-buffer text-buffer? buffer-substring buffer-length buffer-path
                  replace-range! add-hook! remove-hook!)
         (only-in "../../../rally/host/window.rkt" open-window window-close! window-closed? window-root
                  call-after call-soon screens window-set-fullscreen!)
         (only-in "../../../rally/elements/image.rkt" canvas)
         (only-in "../../../rally/signal.rkt" signal signal-ref signal-set! signal-update! signal-map)
         (only-in "../../../rally/root.rkt" root-focus!)
         (only-in "../../../rally/input.rkt" pointer-event? pointer-event-type pointer-event-x pointer-event-y
                  wheel-event? wheel-event-dy key-event? key-event-type key-event-key key-event-mods)
         (only-in "../../../rally/gfx.rkt" fill-rect! draw-text! text-width)
         "../../../rackmac-flow/main.rkt"
         "../../../rackmac-slides/main.rkt"
         "../../../rackmac-mdslides/main.rkt"
         "render.rkt" "show.rkt")

(provide
 (contract-out
  [buffer-deck (->* () (any/c) (or/c #f md-deck?))]
  [deck-key-action (-> any/c (or/c #f symbol?))]
  [apply-show-action (-> show? symbol? show?)]
  [reorder-text (-> md-deck? exact-nonnegative-integer? (or/c -1 1) (or/c string? md-deck?))]
  [minimal-replacement (-> string? string? (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?))]
  [open-slides-viewer! (->* () (any/c) any)]
  [present-slides! (->* () (any/c) any)]
  [slides-viewer-open? (->* () (any/c) boolean?)]))

;; ---- the deck in a buffer -----------------------------------------------------------------------------

(define (buffer-text b) (buffer-substring 0 (buffer-length b) b))

;; The buffer's note as a deck's tree, or #f when its front matter does not make it a deck.
(define (buffer-deck [b (current-buffer)])
  (and (text-buffer? b) (read-md-deck (buffer-text b))))

(define (deck-view t) (slides-lens-get md-slides-lens t))

;; ---- keys --------------------------------------------------------------------------------------------

;; What a key does in the viewer and present mode, or #f.
(define (deck-key-action e)
  (and (key-event? e) (eq? (key-event-type e) 'key-down)
       (let ([k (key-event-key e)] [mods (key-event-mods e)])
         (cond
           [(and (memq 'alt mods) (eq? k 'up)) 'move-up]
           [(and (memq 'alt mods) (eq? k 'down)) 'move-down]
           [(memq k '(right down space page-down pagedown enter #\space #\n)) 'next]
           [(memq k '(left up page-up pageup backspace #\p)) 'prev]
           [(eq? k 'home) 'first]
           [(eq? k 'end) 'last]
           [(memv k '(#\b #\B #\.)) 'black]
           [(eq? k 'escape) 'stop]
           [(and (memq 'meta mods) (eq? k 'enter)) 'present]
           [(eq? k 'f5) 'present]
           [else #f]))))

(define (apply-show-action s a)
  (case a
    [(next) (show-next s)]
    [(prev) (show-prev s)]
    [(first) (show-first s)]
    [(last) (show-last s)]
    [else s]))

;; ---- moving a slide, written back as text --------------------------------------------------------------

;; The deck with slide i moved one place up (-1) or down (1), as the lens writes it back into the
;; text: the new tree, or a sentence saying why it cannot be moved.
(define (reorder-text t i dir)
  (define d (slides-view-deck (deck-view t)))
  (define ss (deck-slides d))
  (define j (+ i dir))
  (cond
    [(md-deck-reorder-refusal t) => values]
    [(not (< -1 j (length ss))) "That slide is already at the end."]
    [else
     (define-values (d2 _) (apply-slide-op d (slide-op:move d (slide-id (list-ref ss i)) j)))
     (with-handlers ([exn:fail:flow-refused? exn-message])
       (slides-lens-put md-slides-lens t d2))]))

;; The one replacement that turns old into new: the common start and end are kept, so the caret and
;; marks outside the changed part stay where they are. (start end text) of old.
(define (minimal-replacement old new)
  (define n (min (string-length old) (string-length new)))
  (define pre (let loop ([i 0]) (if (and (< i n) (char=? (string-ref old i) (string-ref new i))) (loop (add1 i)) i)))
  (define suf (let loop ([i 0])
                (if (and (< i (- n pre))
                         (char=? (string-ref old (- (string-length old) i 1)) (string-ref new (- (string-length new) i 1))))
                    (loop (add1 i))
                    i)))
  (list pre (- (string-length old) suf) (substring new pre (- (string-length new) suf))))

;; ---- the viewer --------------------------------------------------------------------------------------

;; One open viewer per buffer: its window, the show's signal and the sorter's scroll.
(struct viewer (window show scroll black? [present #:mutable] [presenter #:mutable] stop-following))

;; buffer -> viewer; app state, like host.rkt's window: the hooks that follow the text look it up.
(define viewers (make-hasheq))
(define (slides-viewer-open? [b (current-buffer)])
  (define v (hash-ref viewers b #f))
  (and v (not (window-closed? (viewer-window v)))))

(define ui-font (make-font #:size 13 #:family 'swiss #:size-in-pixels? #t))
(define big-font (make-font #:size 28 #:family 'swiss #:size-in-pixels? #t #:weight 'bold))
(define notes-font (make-font #:size 22 #:family 'swiss #:size-in-pixels? #t))
(define chrome (make-color 236 236 238))
(define chrome-dark (make-color 24 24 26))
(define selection (make-color 3 102 214))

(define (paint-viewer g w h s scroll images)
  (define d (show-deck s))
  (fill-rect! g chrome 0 0 w h)
  ;; the sorter
  (for ([r (in-list (sorter-rects d scroll))] [sl (in-list (deck-slides d))] [i (in-naturals 1)]
        #:when (< (- (cadr r)) (cadddr r) (+ h (cadddr r))))
    (match-define (list x y tw th) r)
    (when (= (sub1 i) (show-index s)) (fill-rect! g selection (- x 4) (- y 4) (+ tw 8) (+ th 8)))
    (draw-slide! g d sl #:x x #:y y #:scale (/ tw (deck-width d)) #:number i #:image images)
    (draw-text! g (number->string i) 2 y ui-font "gray"))
  ;; the slide
  (define left sorter-width)
  (define cur (show-slide s))
  (cond
    [cur
     (define-values (x y k) (fit-rect d (+ left 16) 16 (- w left 32) (- h 56)))
     (draw-slide! g d cur #:x x #:y y #:scale k #:step (show-step s) #:number (add1 (show-index s)) #:image images)
     (define info
       (string-append (format "Slide ~a of ~a" (add1 (show-index s)) (show-count s))
                      (if (> (slide-steps cur) 0) (format ", build ~a of ~a" (add1 (show-step s)) (add1 (slide-steps cur))) "")
                      (if (slide-overflows? d cur) ". This slide's text does not fit: split it, or shorten it." "")
                      (if (null? (show-losses s)) ""
                          (format ". ~a" (flow-loss-detail (car (show-losses s)))))))
     (draw-text! g info (+ left 16) (- h 32) ui-font "dimgray")]
    [else (draw-text! g "This deck has no slides yet. Add a slide with a line of three dashes." (+ left 16) 24 ui-font "dimgray")]))

(define (open-slides-viewer! [b (current-buffer)])
  (define t (buffer-deck b))
  (cond
    [(not t) (message "This note is not a slide deck. Put marp: true, or slides: true, in its front matter.")]
    [(slides-viewer-open? b) (void)]
    [else
     (define view (deck-view t))
     (define show-sig (signal (make-show (slides-view-deck view) (slides-view-losses view))))
     (define scroll (signal 0))
     (define black? (signal #f))
     (define images (image-loader (let ([p (buffer-path b)]) (and p (path-only p)))))
     (define (act! a)
       (case a
         [(move-up move-down) (move-slide! b (if (eq? a 'move-up) -1 1))]
         [(present) (present-slides! b)]
         [(black) (signal-update! black? not)]
         [(stop) (stop-presenting! b)]
         [else (signal-update! show-sig (lambda (s) (apply-show-action s a)))]))
     (define c
       (canvas #:grow 1
               #:draw (signal-map (lambda (s y) (lambda (g w h look) (paint-viewer g w h s y images))) show-sig scroll)
               #:on-key (lambda (e) (define a (deck-key-action e)) (when a (act! a)))
               #:on-pointer
               (lambda (e)
                 (cond
                   [(and (pointer-event? e) (eq? (pointer-event-type e) 'pointer-down)
                         (< (pointer-event-x e) sorter-width))
                    (define i (sorter-hit (show-deck (signal-ref show-sig)) (signal-ref scroll)
                                          (pointer-event-x e) (pointer-event-y e)))
                    (when i (signal-update! show-sig (lambda (s) (show-goto s i))))]
                   [(wheel-event? e)
                    (signal-update! scroll (lambda (y) (max 0 (+ y (* 40 (wheel-event-dy e))))))]))))
     (define win (open-window c #:title (format "~a — Slides" (send b get-name)) #:width 1100 #:height 640
                              #:on-close (lambda () (forget-viewer! b))))
     (root-focus! (window-root win) c)
     ;; follow the text: read the deck again once per change (a replacement runs the hook twice)
     (define pending? #f)
     (define (follow! changed)
       (when (and (eq? changed b) (not pending?))
         (set! pending? #t)
         (call-soon (lambda ()
                      (set! pending? #f)
                      (define t2 (buffer-deck b))
                      (when t2
                        (define v2 (deck-view t2))
                        (signal-update! show-sig (lambda (s) (show-with-deck s (slides-view-deck v2) (slides-view-losses v2)))))))))
     (add-hook! 'text-changed follow!)
     (hash-set! viewers b (viewer win show-sig scroll black? #f #f (lambda () (remove-hook! 'text-changed follow!))))
     win]))

(define (forget-viewer! b)
  (define v (hash-ref viewers b #f))
  (when v
    ((viewer-stop-following v))
    (for ([w (list (viewer-present v) (viewer-presenter v))] #:when (and w (not (window-closed? w))))
      (window-close! w))
    (hash-remove! viewers b)))

;; Moves the shown slide one place, as one change to the note's text.
(define (move-slide! b dir)
  (define v (hash-ref viewers b #f))
  (define t (buffer-deck b))
  (when (and v t)
    (define s (signal-ref (viewer-show v)))
    (define r (reorder-text t (show-index s) dir))
    (cond
      [(string? r) (message r)]
      [else
       (match-define (list start end text) (minimal-replacement (md-deck-text t) (write-md-deck r)))
       (unless (replace-range! start end text b)
         (message "The note did not take the change: it is read-only."))])))

;; ---- present mode and the presenter view ---------------------------------------------------------------

(define (paint-present g w h s black? images)
  (fill-rect! g "black" 0 0 w h)
  (define cur (show-slide s))
  (when (and cur (not black?))
    (define d (show-deck s))
    (define-values (x y k) (fit-rect d 0 0 w h))
    (draw-slide! g d cur #:x x #:y y #:scale k #:step (show-step s) #:number (add1 (show-index s)) #:image images)))

(define (clock-text secs)
  (define s (exact-floor secs))
  (format "~a:~a" (quotient s 60) (let ([r (remainder s 60)]) (if (< r 10) (format "0~a" r) r))))

(define (exact-floor x) (inexact->exact (floor x)))

(define (paint-presenter g w h s elapsed images)
  (fill-rect! g chrome-dark 0 0 w h)
  (define d (show-deck s))
  (define cur (show-slide s))
  (define pad 24)
  (define top 64)
  (draw-text! g (clock-text elapsed) pad 16 big-font "white")
  (define count (format "~a / ~a" (add1 (show-index s)) (show-count s)))
  (draw-text! g count (- w pad (text-width g count big-font)) 16 big-font "white")
  (define cw (* 0.6 (- w (* 3 pad))))
  (when cur
    (define-values (x y k) (fit-rect d pad top cw (* 0.6 (- h top pad))))
    (draw-slide! g d cur #:x x #:y y #:scale k #:step (show-step s) #:number (add1 (show-index s)) #:image images))
  (define nx (+ (* 2 pad) cw))
  (define nw (- w nx pad))
  (define nxt (show-next-slide s))
  (draw-text! g (if nxt "Next" "End of the deck") nx top ui-font "gray")
  (when nxt
    (define-values (x y k) (fit-rect d nx (+ top 20) nw (* 0.5 (- h top pad))))
    (draw-slide! g d nxt #:x x #:y (+ top 20) #:scale k #:number (+ 2 (show-index s)) #:image images))
  ;; the notes, wrapped under the current slide
  (define notes (if cur (flow-text (slide-notes cur)) ""))
  (define ny (+ top (* 0.6 (- h top pad)) pad))
  (draw-text! g "Notes" pad ny ui-font "gray")
  (for/fold ([y (+ ny 22)]) ([l (in-list (wrap-words g notes notes-font (- w (* 2 pad))))])
    (draw-text! g l pad y notes-font "white")
    (+ y 30)))

(define (wrap-words g text font width)
  (append*
   (for/list ([para (in-list (string-split text "\n"))])
     (for/fold ([lines '()] [cur ""] #:result (reverse (if (string=? cur "") lines (cons cur lines))))
               ([w (in-list (string-split para))])
       (define try (if (string=? cur "") w (string-append cur " " w)))
       (if (and (> (text-width g try font) width) (not (string=? cur "")))
           (values (cons cur lines) w)
           (values lines try))))))

(define (present-slides! [b (current-buffer)])
  (unless (slides-viewer-open? b) (open-slides-viewer! b))
  (define v (hash-ref viewers b #f))
  (when (and v (not (and (viewer-present v) (not (window-closed? (viewer-present v))))))
    (define show-sig (viewer-show v))
    (define images (image-loader (let ([p (buffer-path b)]) (and p (path-only p)))))
    (define (act! a)
      (case a
        [(stop) (stop-presenting! b)]
        [(black) (signal-update! (viewer-black? v) not)]
        [(move-up move-down present) (void)]
        [else (signal-update! show-sig (lambda (s) (apply-show-action s a)))]))
    (define (key e) (define a (deck-key-action e)) (when a (act! a)))
    (define (click e)
      (when (and (pointer-event? e) (eq? (pointer-event-type e) 'pointer-down)) (act! 'next)))
    ;; the presenter view, with a clock that ticks while it is open
    (define start (current-inexact-milliseconds))
    (define elapsed (signal 0))
    (define pc (canvas #:grow 1
                       #:draw (signal-map (lambda (s e) (lambda (g w h look) (paint-presenter g w h s e images))) show-sig elapsed)
                       #:on-key key #:on-pointer click))
    ;; no drawn menu bar on the two show windows: the slide fills its display, and the presenter view
    ;; is the presenter's whole screen
    (define pwin (open-window pc #:title "Presenter view" #:width 1100 #:height 700 #:menu-bar? #f))
    (define (tick!)
      (unless (window-closed? pwin)
        (signal-set! elapsed (exact-floor (/ (- (current-inexact-milliseconds) start) 1000)))
        (call-after 1000 tick!)))
    (tick!)
    ;; the slide, alone
    (define c (canvas #:grow 1
                      #:draw (signal-map (lambda (s bl) (lambda (g w h look) (paint-present g w h s bl images))) show-sig (viewer-black? v))
                      #:on-key key #:on-pointer click))
    (define win (open-window c #:title "Slides" #:width 1280 #:height 720 #:menu-bar? #f
                             #:on-close (lambda () (stop-presenting! b))))
    (root-focus! (window-root pwin) pc)
    (root-focus! (window-root win) c)
    (define n (length (screens)))
    (window-set-fullscreen! win #t #:screen (if (> n 1) 1 0))
    (when (> n 1) (window-set-fullscreen! pwin #t #:screen 0))
    (set-viewer-present! v win)
    (set-viewer-presenter! v pwin)))

(define (stop-presenting! b)
  (define v (hash-ref viewers b #f))
  (when v
    (define ws (list (viewer-present v) (viewer-presenter v)))
    (set-viewer-present! v #f)
    (set-viewer-presenter! v #f)
    (for ([w (in-list ws)] #:when (and w (not (window-closed? w)))) (window-close! w))))

(module+ test
  (require rackunit (only-in "../../../rally/input.rkt" make-key-event))
  (check-equal? (deck-key-action (make-key-event 'key-down 'right)) 'next)
  (check-equal? (deck-key-action (make-key-event 'key-down 'up #:mods '(alt))) 'move-up)
  (check-equal? (deck-key-action (make-key-event 'key-down 'escape)) 'stop)
  (check-false (deck-key-action (make-key-event 'key-up 'right)))
  (check-equal? (minimal-replacement "abcXdef" "abcYYdef") '(3 4 "YY"))
  (check-equal? (minimal-replacement "aaa" "aaaa") '(3 3 "a"))
  (check-equal? (minimal-replacement "same" "same") '(4 4 ""))
  (define text "---\nmarp: true\n---\n\n# One\n\n---\n\n# Two\n\n---\n\n# Three\n")
  (define t (read-md-deck text))
  (define moved (reorder-text t 0 1))
  (check-true (md-deck? moved))
  (check-equal? (map slide-title (deck-slides (slides-view-deck (deck-view moved)))) '("Two" "One" "Three"))
  (match-define (list s e new) (minimal-replacement text (write-md-deck moved)))
  (check-equal? (string-append (substring text 0 s) new (substring text e)) (write-md-deck moved))
  (check-equal? (reorder-text t 2 1) "That slide is already at the end.")
  (check-equal? (clock-text 75) "1:15"))
