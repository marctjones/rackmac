#lang rackmac/part
;; Slides in a pane: small ones down the left, the chosen one large, and its notes below it. Find opens a bar above.
(require racket/list racket/string rackmac/elements rackmac/shell rackmac/slides)
(provide slides-in-pane start-show!)

;; name: under which the slides are in what was computed from the document; a string says why there are none.
(define (slides-in-pane p name)
  (element-view "Slides" (lambda () (slides p name))))

;; view -> what starts a slide show of what it shows, from the slide it is at or from the first. Only the window's thread uses it.
(define starters (hash))
(define (start-show! view from) (let ([start (hash-ref starters view #f)]) (when start (start from))))

(define (slides p name)
  (define read (signal-map (lambda (all) (and all (hash-ref all name #f))) (document-pane-derived p)))
  (define at (signal 0))           ; the place of the slide that shows, for when the document is read again too
  (signal-view #:grow 1 read
               (lambda (now)
                 (cond [(not now) (said-instead "Reading the slides\u2026")]
                       [(string? now) (said-instead now)]
                       [(zero? (shown-slides-count now)) (said-instead "This presentation has no slides.")]
                       [else (slides-pane p now at)]))))
(define (said-instead words) (column #:grow 1 #:padding 24 (text words #:wrap? #t #:live 'polite)))

(define thumb-width 144)
(define (slides-pane p shown at)
  (define count (shown-slides-count shown))
  (when (>= (signal-peek at) count) (signal-set! at 0))
  (define (go! i) (signal-set! at (max 0 (min (sub1 count) i))))
  (define (go to) (go! (case to [(next) (add1 (signal-peek at))] [(previous) (sub1 (signal-peek at))] [(first) 0] [else (sub1 count)])))
  (define (place i) (format "Slide ~a of ~a" (add1 i) count))
  ;; for who hears the window and does not see it: the words on the slide too
  (define (spoken i) (string-join (filter (lambda (s) (not (string=? s ""))) (list (place i) (shown-slide-text shown i))) ". "))

  (define large (slide-view shown #:index (signal-peek at) #:name (signal-map spoken at) #:on-go go))
  ((document-pane-attach! p) large)

  (define thumb-height (/ thumb-width (shown-slide-ratio shown)))
  (define small
    (list-view #:source (list-source (range count) #:label (lambda (i) (string-join (list (number->string (add1 i)) (shown-slide-title shown i)) " ")))
               #:name "Slides" #:grow 1 #:selected at #:activate-on 'click #:row-height (+ thumb-height 14)
               #:row (lambda (i _selected?)
                       (row #:gap 6 #:padding 7
                            (text (number->string (add1 i)) #:width 28 #:align 'end)
                            (slide-thumb shown #:index i #:width thumb-width #:height thumb-height)))
               #:on-select go!))

  ;; The show goes on when this pane is gone, as when the file was read again. The place is then another pane's, whose slides may be fewer.
  (define (follow! i) (when (eq? (hash-ref starters (document-pane-view p) #f) start) (go! i)))
  (define (start from) (start-slide-show! shown #:index (if (eq? from 'first) (first-shown shown) (signal-peek at)) #:on-slide follow!))

  (define find (make-finder shown (lambda () (signal-peek at)) go! large))
  (define remarks
    (signal-map (lambda (i)
                  (string-join (append (if (shown-slide-hidden? shown i) '("This slide is hidden: a slide show leaves it out.") '()) (shown-slide-missing shown i)) " "))
                at))
  (define notes (signal-map (lambda (i) (shown-slide-notes shown i)) at))
  (define (some? s) (signal-map (lambda (words) (not (string=? words ""))) s))
  (define pane
    (split-pane #:grow 1 #:position (+ thumb-width 64) #:min 100 #:max 320
                small
                (column #:grow 1 #:align 'stretch
                        (finder-bar find)
                        (row #:padding 6 #:gap 6 #:align 'center
                             (button "Previous Slide" #:enabled? (signal-map positive? at) #:action (lambda () (go 'previous)))
                             (button "Next Slide" #:enabled? (signal-map (lambda (i) (< (add1 i) count)) at) #:action (lambda () (go 'next)))
                             (text (signal-map place at) #:live 'polite)
                             (button "Slide Show" #:action (lambda () (start 'here))))
                        (column #:visible? (some? remarks) #:padding 6 (text remarks #:wrap? #t #:foreground 'text-2))
                        large
                        (column #:visible? (some? notes) #:height 110 #:align 'stretch
                                (scroll-area #:grow 1 (column #:padding 10 #:gap 4 (text "Notes" #:foreground 'text-2) (text notes #:wrap? #t)))))))
  (define (tell! i)
    (slide-view-show! large i)
    (list-view-scroll-to! small i)
    ((document-pane-chosen! p) (slide-selection shown i)))
  (while-attached! pane
    (lambda ()
      ((document-pane-commands! p) (hasheq 'find-in-text (finder-show! find) 'find-next (finder-next! find) 'find-previous (finder-previous! find)))
      (tell! (signal-peek at))
      (define name (document-pane-view p))
      (set! starters (hash-set starters name start))
      (define stop (signal-observe! at tell!))
      (lambda ()
        (stop)
        (when (eq? (hash-ref starters name #f) start) (set! starters (hash-remove starters name))))))
  pane)
;; The first slide that is not hidden; with none, the first.
(define (first-shown shown) (or (for/first ([i (in-range (shown-slides-count shown))] #:unless (shown-slide-hidden? shown i)) i) 0))

;; ---- Find -------------------------------------------------------------------------------------------

(struct finder (bar show! next! previous!))

;; Goes from slide to slide that has the words, on it or in its notes, and marks them on the slide.
(define (make-finder shown now go! large)
  (define open? (signal #f))
  (define words (signal ""))
  (define case? (signal #f))
  (define said (signal ""))
  (define any? (signal-map (lambda (w) (not (string=? w ""))) words))
  (define (mark!) (slide-view-find! large (if (signal-peek open?) (signal-peek words) "") (signal-peek case?)))
  (define (look! from back?)
    (mark!)
    (cond
      [(signal-peek any?)
       (define found (shown-slides-search shown (signal-peek words) #:from (modulo from (shown-slides-count shown)) #:case? (signal-peek case?) #:back? back?))
       (signal-set! said (if found (format "Slide ~a" (add1 found)) "No match"))
       (when found (go! found))]
      [else (signal-set! said "")]))
  (define (next!) (if (signal-peek any?) (look! (add1 (now)) #f) (show!)))
  (define (previous!) (if (signal-peek any?) (look! (sub1 (now)) #t) (show!)))
  (define field
    (text-field words #:name "Find" #:placeholder "Find" #:width 200
                #:on-edit (lambda (w) (signal-set! words w) (look! (now) #f)) #:on-enter (lambda (_) (next!))))
  (define (show!)
    (signal-set! open? #t)
    (mark!)
    (focus! field)
    (text-field-select-all! field))
  (define (hide!)
    (signal-set! open? #f)
    (mark!)
    (focus! large))
  (finder (column #:visible? open? #:padding 6 #:align 'stretch #:keys (hash 'escape hide!)
                  (wrap-row #:gap 6
                            field
                            (button "Previous" #:enabled? any? #:action previous!)
                            (button "Next" #:enabled? any? #:action next!)
                            (checkbox "Match case" #:checked? case? #:on-change (lambda (on?) (signal-set! case? on?) (look! (now) #f)))
                            (text said #:live 'polite)
                            (icon-button 'dismiss #:name "Close Find" #:action hide!)))
          show! next! previous!))
