#lang racket/base
;; The pictures of a presentation, decoded as they are first drawn, one at a time and away from the window's thread. Only the window's thread calls
;; what is here. A small one of each stays; of the large ones, only so many pixels, and those of the slide that shows go last.
(require racket/contract/base racket/list
         (only-in "../rally/rally/main.rkt" call-soon) (only-in "../rally/rally/draw.rkt" picture? picture-size)
         "../rackmac-kernel/time.rkt" (only-in "../rackmac-kernel/window.rkt" kernels-own) (only-in "../rackmac-elements/handed.rkt" hand) "shown-picture.rkt")
(provide
 (contract-out
  [slide-pictures? (-> any/c boolean?)]
  [make-slide-pictures (-> hash? slide-pictures?)]                          ; name -> a picture file's bytes
  ;; The picture to draw where it is so many pixels wide, or with 'small the small one, and whether that is all there will be. #f: none yet, or
  ;; none that can be shown. What is not there is decoded, and then the listeners hear of it.
  [slide-picture! (-> slide-pictures? any/c (or/c 'small real?) (values (or/c #f picture?) boolean?))]
  ;; who: any value for one that shows a slide, such as its element, since more than one slide may show at a time. The names on its slide.
  [slide-pictures-wanted! (-> slide-pictures? any/c list? void?)]
  ;; While somebody listens, pictures are decoded; when nobody does, they are let go of. It gives what ends it, and what who wanted is not wanted then.
  [slide-pictures-listen! (-> slide-pictures? any/c (-> any) (-> void?))]))

;; held: name -> entry, or 'bad. queue: names to decode, the next first. wanted: who -> names. full?: the slides that show have more than there is room for.
(struct slide-pictures (bytes held [queue #:mutable] [busy? #:mutable] [wanted #:mutable] [full? #:mutable] [listeners #:mutable] [clock #:mutable]))
;; levels: from the largest that is kept to the small one, or #f when only that is kept.
(struct entry (small [levels #:mutable] [used #:mutable]))
(define (make-slide-pictures bytes) (slide-pictures bytes (make-hash) '() #f (hash) #f '() 0))

(define most-wide 2048)             ; of a large one, or as high
(define most-pixels 48000000)       ; of all the large ones

(define (width-of p) (let-values ([(w _h) (picture-size p)]) w))
(define (pixels-of p) (let-values ([(w h) (picture-size p)]) (* w h)))

(define (slide-picture! s name need)
  (define e (hash-ref (slide-pictures-held s) name #f))
  (define (ask!) (request! s name (not (eq? need 'small))))
  (cond
    [(eq? e 'bad) (values #f #t)]
    [(not e) (ask!) (values #f #f)]
    [(or (eq? need 'small) (<= need (width-of (entry-small e)))) (values (entry-small e) #t)]
    [(entry-levels e)
     (set-slide-pictures-clock! s (add1 (slide-pictures-clock s)))
     (set-entry-used! e (slide-pictures-clock s))
     (values (or (for/last ([p (in-vector (entry-levels e))] #:when (>= (width-of p) need)) p) (vector-ref (entry-levels e) 0)) #t)]
    [(slide-pictures-full? s) (values (entry-small e) #t)]
    [else (ask!) (values (entry-small e) #f)]))

(define (slide-pictures-wanted! s who names)
  (unless (equal? names (hash-ref (slide-pictures-wanted s) who #f))
    (set-slide-pictures-wanted! s (hash-set (slide-pictures-wanted s) who names))
    (set-slide-pictures-full?! s #f)))
(define (wanted? s name) (for/or ([names (in-hash-values (slide-pictures-wanted s))]) (and (member name names) #t)))

(define (slide-pictures-listen! s who its-tell)
  (define tell (hand its-tell))      ; a part's runs as that part
  (set-slide-pictures-listeners! s (cons tell (slide-pictures-listeners s)))
  (lambda ()
    (set-slide-pictures-listeners! s (remq tell (slide-pictures-listeners s)))
    (set-slide-pictures-wanted! s (for/hash ([(w names) (in-hash (slide-pictures-wanted s))] #:unless (or (equal? w who) (and (pair? w) (equal? (car w) who)))) (values w names)))
    (when (null? (slide-pictures-listeners s))
      (set-slide-pictures-queue! s '())
      (hash-clear! (slide-pictures-held s)))))

;; ---- decoding ---------------------------------------------------------------------------------------

(define (request! s name first?)
  (define others (remove name (slide-pictures-queue s)))
  (cond [(not (hash-has-key? (slide-pictures-bytes s) name)) (hash-set! (slide-pictures-held s) name 'bad)]
        [else
         (unless (equal? name (slide-pictures-busy? s)) (set-slide-pictures-queue! s (if first? (cons name others) (append others (list name)))))
         ;; after what is being drawn now
         (call-soon (lambda () (next! s)))])
  (void))

(define (next! s)
  (define queue (slide-pictures-queue s))
  (unless (or (slide-pictures-busy? s) (null? queue) (null? (slide-pictures-listeners s)))
    (define name (car queue))
    (set-slide-pictures-queue! s (cdr queue))
    (set-slide-pictures-busy?! s name)
    (decode (hash-ref (slide-pictures-bytes s) name)
            (lambda (levels)
              (set-slide-pictures-busy?! s #f)
              (unless (null? (slide-pictures-listeners s))
                (keep! s name levels)
                (for ([tell (in-list (slide-pictures-listeners s))]) (tell)))
              (next! s)))))

;; done: is given the levels, or #f, on the window's thread.
(define decode
  (kernels-own
   (lambda (bytes done)
     (spawn-task #:name 'read-picture #:parallel? #f
                 (lambda (_w)
                   (define levels
                     (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: a picture on a slide: ~a" (exn-message e)) #f)])
                       (define all (vector->list (shown-picture-levels (with-levels (read-shown bytes)))))
                       (define (fits? p) (let-values ([(w h) (picture-size p)]) (<= (max w h) most-wide)))
                       (list->vector (or (memf fits? all) (take-right all 1)))))
                   (call-soon (lambda () (done levels))))))))

(define (keep! s name levels)
  (define held (slide-pictures-held s))
  (cond
    [(not levels) (hash-set! held name 'bad)]
    [else
     (define small (vector-ref levels (sub1 (vector-length levels))))
     (define size (pixels-of (vector-ref levels 0)))
     (define its? (wanted? s name))
     (define (total) (for/sum ([e (in-hash-values held)] #:when (and (entry? e) (entry-levels e))) (pixels-of (vector-ref (entry-levels e) 0))))
     (define (oldest)
       (for/fold ([found #f]) ([(n e) (in-hash held)]
                               #:when (and (entry? e) (entry-levels e) (not (wanted? s n)) (or (not found) (< (entry-used e) (entry-used found)))))
         e))
     (define room?
       (and its?
            (let make-room ()
              (or (<= (+ size (total)) most-pixels)
                  (let ([e (oldest)]) (and e (begin (set-entry-levels! e #f) (make-room))))))))
     (when (and its? (not room?)) (set-slide-pictures-full?! s #t))
     (hash-set! held name (entry small (and room? levels) (slide-pictures-clock s)))]))
