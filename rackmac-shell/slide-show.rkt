#lang racket/base
;; A slide show (docs/SLIDES.md): the slides full screen, and with a second display the notes, the next slide and a clock on the other. It goes on when
;; the document's pane goes away, as when another tab is chosen, and ends with Escape or when one of its windows is closed. One runs at a time.
(require racket/contract/base racket/string
         (only-in "../rally/rally/main.rkt" button call-after column computed focus! host-screen-work open-window row screens scroll-area signal
                  signal-map signal-observe! signal-peek signal-ref signal-set! split-pane text window-close! window-closed? window-set-fullscreen! window?)
         (only-in "../rally/rally/draw.rkt" rect-h rect-w)
         "look.rkt" "slide-steps.rkt" "slide-view.rkt" "stop.rkt")
(provide
 (contract-out
  ;; on-slide: is given the place of each slide the show goes to. on-link: where a link that was clicked leads out of the slides, and its words.
  [start-slide-show! (->* (shown-slides?) (#:index exact-nonnegative-integer? #:on-slide (-> exact-nonnegative-integer? any) #:on-link (or/c #f (-> any/c string? any))) void?)]
  [end-slide-show! (-> void?)]
  ;; for tests, which have one display
  [open-show! (->* (shown-slides? exact-nonnegative-integer? (-> exact-nonnegative-integer? any) exact-nonnegative-integer? (or/c #f exact-nonnegative-integer?))
                   (#:swap (or/c #f (-> any)) #:began real? #:on-link (or/c #f (-> any/c string? any))) show?)]
  [running-show (-> (or/c #f show?))]
  [show? (-> any/c boolean?)]
  [show-at (-> show? any/c)]                       ; a signal of the slide's place, or 'end
  [show-slides-window (-> show? window?)]
  [show-notes-window (-> show? (or/c #f window?))]
  ;; The slides part says how a slide is drawn. A show uses that.
  [use-slide-views! (-> procedure? procedure? void?)]))

(define make-view #f)
(define prepare-view! #f)
(define (use-slide-views! make prepare!)
  (set! make-view make)
  (set! prepare-view! prepare!))
(define (slide-view shown #:index [index 0] #:name [name "Slide"] #:on-go [on-go #f] #:on-link [on-link #f] #:ground [ground #f])
  (unless make-view (error 'slide-show "the slides part has not said how a slide is drawn"))
  (make-view shown #:index index #:name name #:on-go on-go #:on-link on-link #:ground ground))
(define (slide-view-prepare! el i)
  (unless prepare-view! (error 'slide-show "the slides part has not said how a slide is drawn"))
  (prepare-view! el i))


;; end!: closes its windows, of which one may be closing already.
(struct show (at slides-window notes-window end!))
(define running #f)
(define (running-show) running)
(define (end-slide-show!) (when running ((show-end! running) #f)))

(define (start-slide-show! shown #:index [index 0] #:on-slide [on-slide void] #:on-link [on-link #f])
  (define began (current-inexact-monotonic-milliseconds))
  (let open ([index index] [swapped? #f])
    (define-values (for-slides for-notes) (show-displays (length (screens)) #:swapped? swapped?))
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
  ;; the slide that is drawn: at the end, the last one that was
  (define drawn (signal index))
  (define (go to) (signal-set! at (show-step (signal-peek at) to #:count count #:hidden? hidden?)))
  (define (follow! target words)
    (define place (shown-slide-link-place shown (signal-peek drawn) target))
    (cond [place (signal-set! at place)] [on-link (on-link target words)]))
  (define following (signal-map (lambda (i) (show-step i 'next #:count count #:hidden? hidden?)) at))

  (define ended? #f)
  (define (end! closing)
    (unless ended?
      (set! ended? #t)
      (when (eq? running its) (set! running #f))
      (stop)
      (for ([w (in-list (list slides-window notes-window))])
        (when (and w (not (eq? w closing)) (not (window-closed? w))) (window-close! w)))))
  (define (leave!) (end! #f))
  (define keys (hash 'escape leave!))
  (define stop
    (signal-observe! at (lambda (i)
                          (unless (eq? i 'end)
                            (signal-set! drawn i)
                            (on-slide i))
                          (prepare!))))
  ;; the next slide's pictures are decoded while this one shows
  (define (prepare!) (let ([i (signal-peek following)]) (unless (eq? i 'end) (slide-view-prepare! slides i))))
  (define (words i) (if (eq? i 'end) end-words (string-join (list (place i count) (shown-slide-text shown i)) ". ")))

  (define slides
    (slide-view shown #:index drawn #:name (signal-map words at) #:on-go go #:on-link follow! #:ground (signal-map (lambda (i) (if (eq? i 'end) 'end 'black)) at)))
  (define-values (notes-page its-slide)
    (if for-notes (speakers-page shown at drawn following go follow! keys began leave! swap! (lambda () ended?)) (values #f #f)))
  (define (opened page title screen)
    (define work (host-screen-work (list-ref (screens) screen)))
    (define w
      (open-window (hear-stop! page) #:title title #:screen screen #:x 0 #:y 0 #:width (rect-w work) #:height (rect-h work) #:menu-bar? #f #:follow-appearance window-theme
                   #:on-close (lambda () (end! w))))
    w)
  (define notes-window (and for-notes (opened notes-page "Notes" for-notes)))
  (define slides-window (opened (column #:grow 1 #:align 'stretch #:keys keys slides) "Slide Show" for-slides))
  (define its (show at slides-window notes-window end!))
  (set! running its)
  (when notes-window (focus! its-slide notes-window))
  (focus! slides slides-window)
  (window-set-fullscreen! slides-window #t #:screen for-slides)
  (prepare!)
  its)

(define (place i count) (format "Slide ~a of ~a" (add1 i) count))

;; What the speaker sees: the slide that shows, the next one, the notes and how long it has been.
(define (speakers-page shown at drawn following go on-link keys began leave! swap! ended?)
  (define count (shown-slides-count shown))
  (define passed (signal 0))
  (let tick ()
    (unless (ended?)
      (signal-set! passed (- (current-inexact-monotonic-milliseconds) began))
      (void (call-after 1000 tick))))
  (define more? (signal-map (lambda (i) (not (eq? i 'end))) following))
  (define next-slide (computed (lambda () (let ([i (signal-ref following)]) (if (eq? i 'end) (signal-ref drawn) i)))))
  (define notes (signal-map (lambda (i) (let ([s (shown-slide-notes shown i)]) (if (string=? s "") "This slide has no notes." s))) drawn))
  (define large (slide-view shown #:index drawn #:name (signal-map (lambda (i) (place i count)) drawn) #:on-go go #:on-link on-link))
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
