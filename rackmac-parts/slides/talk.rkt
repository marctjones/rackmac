#lang rackmac/part
;; A slide show (docs/SLIDES.md): the slides full screen, and with a second display the notes, the next slide and a clock on the other. It goes on when
;; the document's pane goes away, as when another tab is chosen, and ends with Escape or when one of its windows is closed. One runs at a time.
(require racket/string rackmac/elements rackmac/slides "shown.rkt" "steps.rkt" "view.rkt")
(provide start-slide-show! open-show! end-slide-show! running-show show-at)

;; on-slide: is given the place of each slide the show goes to. on-link: where a link that was clicked leads out of the slides, and its words.
;; at: a signal of the slide's place, or 'end.
(struct show (at end!))
(define running #f)
(define (running-show) running)
(define (end-slide-show!) (when running ((show-end! running))))

(define (start-slide-show! shown #:index [index 0] #:on-slide [on-slide void] #:on-link [on-link #f])
  (define began (current-inexact-monotonic-milliseconds))
  (let open ([index index] [swapped? #f])
    (define-values (for-slides for-notes) (show-displays (display-count) #:swapped? swapped?))
    (define now #f)
    (define (swap!)
      (define at (signal-peek (show-at now)))
      (open (if (eq? at 'end) (sub1 (shown-slides-count shown)) at) (not swapped?)))
    (set! now (open-show! shown index on-slide for-slides for-notes #:swap swap! #:began began #:on-link on-link))
    (void)))

(define (open-show! shown index on-slide for-slides for-notes #:swap [swap! #f] #:began [began (current-inexact-monotonic-milliseconds)] #:on-link [on-link #f])
  (end-slide-show!)
  (define count (shown-slides-count shown))
  (define (hidden? i) (shown-slide-hidden? shown i))
  (define at (signal index))
  (define step (signal 0))         ; how much there is of what comes one after the other on it
  ;; the slide that is drawn: at the end, the last one that was
  (define drawn (signal index))
  (define (go-to! i its-step) (with-transaction (signal-set! step its-step) (signal-set! at i)))
  (define (go to)
    (define-values (i its-step) (show-move (signal-peek at) (signal-peek step) to #:count count #:hidden? hidden? #:steps (lambda (i) (shown-slide-steps shown i))))
    (go-to! i its-step))
  (define (follow! target words)
    (define place (shown-slide-link-place shown (signal-peek drawn) target))
    (cond [place (go-to! place 0)] [on-link (on-link target words)]))
  (define following (signal-map (lambda (i) (show-step i 'next #:count count #:hidden? hidden?)) at))

  (define ended? #f)
  (define (leave!)
    (unless ended?
      (set! ended? #t)
      (when (eq? running its) (set! running #f))
      (stop)
      (close-full-screen! windows)))
  (define keys (hash 'escape leave!))
  (define stop
    (signal-observe! at (lambda (i)
                          (unless (eq? i 'end)
                            (signal-set! drawn i)
                            (on-slide i))
                          (prepare!))))
  ;; the next slide's pictures are decoded while this one shows
  (define (prepare!) (let ([i (signal-peek following)]) (unless (eq? i 'end) (slide-view-prepare! slides i))))
  ;; at the end the last slide is drawn as it was
  (define its-step (computed (lambda () (if (eq? (signal-ref at) 'end) (shown-slide-steps shown (signal-ref drawn)) (signal-ref step)))))
  (define (words i) (if (eq? i 'end) end-words (string-join (list (place i count) (shown-slide-text shown i)) ". ")))

  (define slides
    (slide-view shown #:index drawn #:step its-step #:name (signal-map words at) #:on-go go #:on-link follow! #:ground (signal-map (lambda (i) (if (eq? i 'end) 'end 'black)) at)))
  (define-values (notes-page its-slide)
    (if for-notes (speakers-page shown at drawn its-step following go follow! keys began leave! swap! (lambda () ended?)) (values #f #f)))
  (define its (show at leave!))
  (define windows
    (open-full-screen! (cons (list "Slide Show" (column #:grow 1 #:align 'stretch #:keys keys slides) for-slides slides)
                             (if for-notes (list (list "Notes" notes-page for-notes its-slide)) '()))
                       #:on-close leave!))
  (set! running its)
  (prepare!)
  its)

(define (place i count) (format "Slide ~a of ~a" (add1 i) count))

;; What the speaker sees: the slide that shows, the next one, the notes and how long it has been.
(define (speakers-page shown at drawn step following go on-link keys began leave! swap! ended?)
  (define count (shown-slides-count shown))
  (define passed (signal 0))
  (let tick ()
    (unless (ended?)
      (signal-set! passed (- (current-inexact-monotonic-milliseconds) began))
      (void (call-after 1000 tick))))
  (define more? (signal-map (lambda (i) (not (eq? i 'end))) following))
  (define next-slide (computed (lambda () (let ([i (signal-ref following)]) (if (eq? i 'end) (signal-ref drawn) i)))))
  (define notes (signal-map (lambda (i) (let ([s (shown-slide-notes shown i)]) (if (string=? s "") "This slide has no notes." s))) drawn))
  (define large (slide-view shown #:index drawn #:step step #:name (signal-map (lambda (i) (place i count)) drawn) #:on-go go #:on-link on-link))
  (define page
    (column #:grow 1 #:align 'stretch #:keys keys
            (row #:padding 8 #:gap 8 #:align 'center
                 (button "Previous Slide" #:action (lambda () (go 'previous)))
                 (button "Next Slide" #:enabled? (signal-map (lambda (i) (not (eq? i 'end))) at) #:action (lambda () (go 'next)))
                 (text (signal-map (lambda (i) (if (eq? i 'end) end-words (place i count))) at) #:live 'polite)
                 (text (signal-map clock-text passed) #:name "Time since the start" #:font 'heading)
                 (and swap! (button "Swap Displays" #:action swap!))
                 (button "End Slide Show" #:action leave!))
            (split-pane #:grow 1 #:position 760 #:min 240
                        large
                        (column #:grow 1 #:align 'stretch
                                (column #:padding 8 (text (signal-map (lambda (m?) (if m? "Next" "This is the last slide.")) more?) #:foreground 'text-2))
                                (column #:visible? more? #:height 260 #:align 'stretch
                                        (slide-view shown #:index next-slide #:name "Next slide" #:on-go go))
                                (scroll-area #:grow 1 (column #:padding 16 (text notes #:wrap? #t #:font 'heading)))))))
  (values page large))
