#lang rackmac/part
;; The pages of a PDF file (docs/PDF.md). A canvas that hears the pointer takes the right click, so a page is an element of its own.
;; What is drawn of it is a rough picture of the whole page, made once, and over it sharp tiles for what is in view. Painting takes what there is and
;; asks for nothing: after each frame look! sees what is in view and lacking, and says so to the file, which forgets what it was told before.
(require racket/list racket/match racket/math racket/string rackmac/elements rackmac/pdf)
(provide pdf-view pdf-view-go! pdf-view-zoom! pdf-view-copy! pdf-view-find! pdf-view-find-next! pdf-view-page pdf-view-selected? pdf-view-turn!)

;; ---- what a view knows ------------------------------------------------------------------------------

;; Only the window's thread uses it. fit: 'width, 'page or #f. next: where to scroll once the pages are laid out again, (cons y x), or #f. backing: device pixels to a unit.
;; rough: page -> picture. tiles: key -> (cons picture when last in view), pixels of them in all. failed: keys of what cannot be drawn. wanted: what was asked last.
;; at-link: the link that the keyboard is at, (list* page link box), or #f. left: where it was when it closed, or the start, until it is there. place: where it is, as keep! was told last. turns: which pages were turned, as this has them. gone: (cons page offset), the page that was gone to or turned and where the pages stood then, #f until they are drawn there, or #f. keep!, leaving! and follow-link!: what pdf-view was given.
;; late: page -> whether it is known to take long, once its first picture was asked for. words, links: page -> what there is, or 'asked. from, to: (cons page place) of the selection, or #f. matches: page -> places, searching: which search is on, match: (cons page n) or #f.
(struct look (shown pages scroll [placed #:mutable] [fit #:mutable] [next #:mutable] [room #:mutable] [backing #:mutable]
                    rough late tiles [clock #:mutable] failed [wanted #:mutable] words links [from #:mutable] [to #:mutable]
                    [matches #:mutable] [searching #:mutable] [match #:mutable] [tell #:mutable] [page #:mutable] [hover #:mutable]
                    [at-link #:mutable] [left #:mutable] [place #:mutable] [turns #:mutable] [gone #:mutable] keep! leaving! follow-link!) #:authentic)
(define (look-of el) (hash-ref (element-data el) 'look))
(define (count l) (shown-pdf-count (look-shown l)))
(define (sheet l i) (list-ref* (look-pages l) i))
(define (list-ref* pages i) (vector-ref (hash-ref (element-data pages) 'sheets) i))
(define (repaint! l i) (invalidate! (sheet l i) '(paint)))
(define (turn-of l i) (hash-ref (look-turns l) i 0))
(define (points l) (* units-a-point (pages-placed-zoom (look-placed l))))      ; units to a point

;; ---- a page -----------------------------------------------------------------------------------------

(define most-rough 900)              ; pixels, of the longer side
(define (paint-sheet el g w h)
  (define l (look-of el))
  (define i (property el 'index))
  (define backing (gfx-backing-scale g))
  (unless (= backing (look-backing l)) (set-look-backing! l backing))
  (fill-rect! g "#ffffff" 0 0 w h)
  (define rough (hash-ref (look-rough l) i #f))
  (when rough (draw-image-scaled! g rough 0 0 w h))
  (define-values (scale wide high) (drawn-size l i))
  (for ([(key t) (in-hash (look-tiles l))] #:when (and (eqv? (first key) i) (= (second key) scale)))
    (match-define (list _ _ x y tw th) key)
    (draw-image-scaled! g (car t) (/ x backing) (/ y backing) (/ tw backing) (/ th backing)))
  (define instead
    (cond [rough #f]
          [(hash-ref (look-failed l) (list i 'rough) #f) "This page cannot be shown."]
          [(hash-ref (look-late l) i #f) "Loading this page\u2026"]
          [else #f]))
  (when instead
    (draw-text! g w (min h 60) instead (hasheq 'foreground "#5f6368" 'font (font #:size 13)) #:align 'center))
  (define by (points l))
  (define words (words-now l i))
  (define (mark! range color)
    (for ([b (in-list (words-boxes words (car range) (cdr range)))])
      (match-define (list left top right bottom) b)
      (fill-rect! g color (* by left) (* by top) (* by (- right left)) (* by (- bottom top)))))
  (when words
    (for ([m (in-list (hash-ref (look-matches l) i '()))] [n (in-naturals)])
      (mark! m (if (equal? (look-match l) (cons i n)) "#80ff9632" "#60ffe600")))
    (define chosen (chosen-on l i))
    (when chosen (mark! chosen "#501a73e8")))
  (match (look-at-link l)
    [(list* (== i) link _box)
     (for ([b (in-list (pdf-link-boxes link))])
       (match-define (list left top right bottom) b)
       (stroke-rect! g "#1a73e8" 2 (- (* by left) 2) (- (* by top) 2) (+ (* by (- right left)) 4) (+ (* by (- bottom top)) 4)))]
    [_ (void)])
  (stroke-rect! g "#40808080" 1 0 0 w h))
(define (drawn-size l i)       ; pixels to a point, and the page's in all
  (define-values (b p) (values (look-backing l) (look-placed l)))
  (values (* b (points l)) (max 1 (exact-ceiling* (* b (page-width p i)))) (max 1 (exact-ceiling* (* b (page-height p i))))))
(define (exact-ceiling* v) (inexact->exact (ceiling v)))

(define-element pdf-sheet
  #:properties (properties [index 0])
  #:content 'index
  #:intrinsic (lambda (el) (let ([l (look-of el)]) (size (page-width (look-placed l) (property el 'index)) (page-height (look-placed l) (property el 'index)))))
  #:paint paint-sheet
  #:semantics (lambda (el)
                (define l (look-of el))
                (define i (property el 'index))
                (define words (words-now l i))
                (define (chosen) (or (chosen-on l i) '(0 . 0)))
                (pdf-page-semantics #:role 'label #:name (shown-pdf-page-words (look-shown l) i) #:text (lambda () (shown-pdf-text-read (look-shown l) i))
                                    #:text-runs (and words (lambda () (pdf-page-text words (car (chosen)) (cdr (chosen)))))
                                    #:text-bounds (and words (pdf-page-text-bounds words (points l)))
                                    #:actions (if words
                                                  (hasheq 'set-selection (lambda (p) (when (pair? p) (select! l (cons i (car p)) (cons i (cdr p))) (invalidate! el '(accessibility)))))
                                                  (hasheq)))))

;; ---- all pages --------------------------------------------------------------------------------------

(define (lay-pages el c)
  (define l (look-of el))
  (define p (look-placed l))
  (define wide (max (constraints-min-w c) (pages-placed-width p)))
  (for ([s (in-list (element-children el))] [i (in-naturals)])
    (define-values (w h) (values (page-width p i) (page-height p i)))
    (layout-child! s (constraints w w h h))
    (place-child! s (quotient (- wide w) 2) (vector-ref (pages-placed-tops p) i)))
  (size wide (pages-placed-height p)))
(define-element pdf-pages
  #:intrinsic (lambda (el) (let ([p (look-placed (look-of el))]) (size (pages-placed-width p) (pages-placed-height p))))
  #:layout lay-pages
  #:hit (lambda (_el _x _y) #t)
  #:on-event (lambda (el e) (on-pages el e))
  #:cursor (lambda (el x y)
             (define l (look-of el))
             (define-values (i px py) (point-at l x y))
             (define words (and i (words-now l i)))
             (cond [(and i (not (held? el)) (link-at l i px py)) 'pointer]
                   [(and words (words-at? words px py)) 'text]
                   [else #f]))
  #:role 'group)
;; Whether the button is down. The page that was hit is what is pressed, and not this.
(define (held? el) (hash-has-key? (element-data el) 'began))
;; The page nearest to a point of the pages, and where that is on it, in points.
(define (point-at l x y)
  (define p (look-placed l))
  (define i (page-at p y))
  (define wide (size-w (element-size (look-pages l))))
  (values i (/ (- x (quotient (- wide (page-width p i)) 2)) (points l)) (/ (- y (vector-ref (pages-placed-tops p) i)) (points l))))

;; ---- the frame: the keyboard, and what shows -----------------------------------------------------------

(define-element pdf-frame
  #:properties (properties [on-page void] [on-zoom void] [on-hover void])
  #:intrinsic (lambda (_el) (size 60 60))
  #:layout (lambda (el c)
             (define l (look-of el))
             (define scroll (look-scroll l))
             (define-values (w h) (values (constraints-max-w c) (constraints-max-h c)))
             (unless (equal? (look-room l) (cons w h))
               (set-look-room! l (cons w h))
               (when (look-fit l) (place! l (fitted l))))
             (match (look-left l)
               [(list page down _) (set-look-next! l (cons (max 0 (offset-of l page down)) 0)) (set-look-left! l #f)]
               [_ (void)])
             (define its (layout-child! scroll c))
             (define next (look-next l))
             (when next
               (set-look-next! l #f)
               (when (scroll-area-scroll-to! scroll (car next) (cdr next)) (layout-child! scroll c)))
             (place-child! scroll 0 0)
             its)
  #:on-event (lambda (el e) (on-frame el e))
  #:focusable? #t
  #:edits (lambda (el) (hasheq 'select-all #t 'copy (pdf-view-selected? el)))
  #:role 'group)

(define (fitted l)
  (define-values (w h) (values (car (look-room l)) (cdr (look-room l))))
  (define sizes (pages-placed-sizes (look-placed l)))
  (define widest (for/fold ([a (vector-ref sizes 0)]) ([b (in-vector sizes)]) (cons (max (car a) (car b)) (cdr a))))
  ;; for the bar at the side
  (fitting-zoom (if (eq? (look-fit l) 'width) widest (vector-ref sizes (look-page l))) (look-fit l) (- w 10) h))
;; Another zoom, with what is in the middle of the view staying there; or at x and y of the view, and the point of the pages that is to be there.
(define (place! l zoom [at-x #f] [at-y #f])
  (define old (look-placed l))
  (unless (= zoom (pages-placed-zoom old))
    (put! l (place-pages (pages-placed-sizes old) zoom) at-x at-y)
    (call-soon (lambda () (run-callback! (frame-of l) 'on-zoom zoom)))))
(define (put! l new [at-x #f] [at-y #f])
  (define old (look-placed l))
  (let ([zoom (pages-placed-zoom new)])
    (define-values (y x) (values (scroll-area-offset (look-scroll l)) (scroll-area-offset-x (look-scroll l))))
    (define h (cdr (look-room l)))
    (define w (car (look-room l)))
    (define by (/ zoom (pages-placed-zoom old)))
    (define up (or at-y (/ h 2)))
    (set-look-next! l (cons (offset-after old new (+ y (- up (/ h 2))) h) (max 0 (- (* by (+ x (or at-x (/ w 2)))) (or at-x (/ w 2))))))
    (when at-y (set-look-next! l (cons (max 0 (- (car (look-next l)) (- up (/ h 2)))) (cdr (look-next l)))))
    (set-look-placed! l new)
    ;; the frame too, which scrolls once they are laid out
    (invalidate! (frame-of l) '(measure))
    (invalidate! (look-pages l) '(measure paint))
    (for ([s (in-list (element-children (look-pages l)))]) (invalidate! s '(measure paint)))))
;; Pages that were turned here, or where the same file shows a second time. What was made of them is of no use any more; the words that are selected or found are the same ones.
(define (turned! l)
  (define-values (was now) (values (look-turns l) (shown-pdf-turns (look-shown l))))
  (define others (for/list ([i (in-list (remove-duplicates (append (hash-keys was) (hash-keys now))))] #:unless (eqv? (hash-ref was i 0) (hash-ref now i 0))) i))
  (set-look-turns! l now)
  (for ([kept (in-list (list (look-rough l) (look-late l) (look-words l) (look-links l)))] #:when #t [i (in-list others)]) (hash-remove! kept i))
  (for ([kept (in-list (list (look-tiles l) (look-failed l)))] #:when #t [key (in-list (hash-keys kept))] #:when (memv (car key) others)) (hash-remove! kept key))
  (when (and (look-at-link l) (memv (car (look-at-link l)) others)) (go-to-link! l #f))
  (set-look-wanted! l '())
  (put! l (place-pages (shown-pdf-sizes (look-shown l)) (pages-placed-zoom (look-placed l))))
  (when (and (look-fit l) (look-room l)) (place! l (fitted l)))
  (for ([i (in-list others)]) (repaint! l i)))
(define (frame-of l) (hash-ref (element-data (look-pages l)) 'frame))

(define key-step 40)
(define (on-frame el e)
  (define l (look-of el))
  (define scroll (look-scroll l))
  (define (by dy [dx 0]) (scroll-area-scroll-to! scroll (+ (scroll-area-offset scroll) dy) (+ (scroll-area-offset-x scroll) dx)) #t)
  (define view (max key-step (- (cdr (look-room l)) (* 2 key-step))))
  (define (edit! what)
    (case what
      [(select-all) (select-all! l) #t]
      [(copy) (and (pdf-view-selected? el) (begin (pdf-view-copy! el) #t))]
      [else #f]))
  (cond
    [(edit-event? e) (edit! (event-type e))]
    [(and (key-event? e) (eq? (event-type e) 'key-down))
     (define-values (key mods) (values (key-event-key e) (event-mods e)))
     (cond
       [(and (shortcut? e) (null? (remove* '(meta control) mods))) (case key [(#\c) (edit! 'copy)] [(#\a) (edit! 'select-all)] [else #f])]
       [(and (equal? mods '(shift)) (eqv? key #\space)) (by (- view))]
       [(and (eq? key 'tab) (null? (remove* '(shift) mods))) (next-link! l (pair? mods))]
       [(null? mods)
        (case key
          [(down) (by key-step)] [(up) (by (- key-step))] [(left) (by 0 (- key-step))] [(right) (by 0 key-step)]
          [(page-down #\space) (by view)] [(page-up) (by (- view))]
          [(home) (scroll-area-scroll-to! scroll 0) #t] [(end) (scroll-area-scroll-to! scroll (pages-placed-height (look-placed l))) #t]
          [(enter) (match (look-at-link l) [(cons i link) (follow! l i link) #t] [_ #f])]
          [(escape) (cond [(look-at-link l) (go-to-link! l #f) #t] [(look-from l) (select! l #f #f) #t] [else #f])]
          [else #f])]
       [else #f])]
    [else #f]))

;; ---- the pointer: what is selected, and links -----------------------------------------------------------

(define (words-now l i) (let ([w (hash-ref (look-words l) i #f)]) (and (pdf-words? w) w)))
(define (link-at l i x y)
  (define all (hash-ref (look-links l) i #f))
  (and (list? all)
       (for*/first ([k (in-list all)] [b (in-list (pdf-link-boxes k))] #:when (and (<= (first b) x (third b)) (<= (second b) y (fourth b)))) (cons k b))))

;; ---- links by the keyboard ------------------------------------------------------------------------------

;; Tab goes through the links of the pages that show, and after the last one on to what follows the pages, as it does elsewhere: that is #f.
(define (next-link! l back?)
  (define offset (scroll-area-offset (look-scroll l)))
  (define high (cdr (look-room l)))
  (define-values (from to) (pages-between (look-placed l) offset (+ offset high)))
  (define all (for*/list ([i (in-range from (add1 to))] [k (in-list (let ([its (hash-ref (look-links l) i #f)]) (if (list? its) its '())))] #:when (pair? (pdf-link-boxes k)))
                (list* i k (first (pdf-link-boxes k)))))
  (define (y-of link side) (+ (vector-ref (pages-placed-tops (look-placed l)) (car link)) (* (points l) (side (cddr link)))))
  (define at (and (look-at-link l) (index-of all (look-at-link l))))
  (define on
    (cond [at (define n (if back? (sub1 at) (add1 at))) (and (< -1 n (length all)) (list-ref all n))]
          [back? (findf (lambda (k) (<= (y-of k fourth) (+ offset high))) (reverse all))]
          [else (findf (lambda (k) (>= (y-of k second) offset)) all)]))
  (go-to-link! l on)
  (and on #t))
(define (go-to-link! l to)
  (define was (look-at-link l))
  (set-look-at-link! l to)
  (for ([k (in-list (list was to))] #:when k) (repaint! l (car k)))
  (when to (show-box! l (car to) (cddr to)))
  (hover! l (and to (link-in-words l (car to) (cdr to)))))
(define (link-in-words l i link)
  (define said (words-in-link l i link))
  (define goes (match (pdf-link-target (car link)) [(list 'place page _) (format "page ~a" (shown-pdf-page-name (look-shown l) page))] [(list 'address s) s] [_ "something that Rackmac does not open"]))
  (if (string=? said "") (format "Link to ~a" goes) (format "Link \u201C~a\u201D to ~a" said goes)))
(define (words-in-link l i link)
  (match-define (list left top right bottom) (cdr link))
  (define words (words-now l i))
  (define y (/ (+ top bottom) 2))
  (if words
      (let ([a (words-place-at words left y)] [b (words-place-at words right y)]) (string-trim (substring (pdf-words-text words) (min a b) (max a b))))
      ""))

(define (before? a b) (or (< (car a) (car b)) (and (= (car a) (car b)) (<= (cdr a) (cdr b)))))
(define (in-order l) (let ([a (look-from l)] [b (look-to l)]) (cond [(not a) (values #f #f)] [(before? a b) (values a b)] [else (values b a)])))
;; What is selected of this page, or #f. The words of a page that was not read yet have no end.
(define (chosen-on l i)
  (define-values (a b) (in-order l))
  (and a (<= (car a) i (car b))
       (cons (if (= i (car a)) (cdr a) 0) (if (= i (car b)) (cdr b) most-letters))))
(define most-letters 100000000)
(define (select! l from to)
  (define (marked) (let-values ([(a b) (in-order l)]) (if a (cons (car a) (car b)) #f)))
  (define was (marked))
  (set-look-from! l from)
  (set-look-to! l to)
  (define now (marked))
  (define-values (first-page last-page) (cond [(and was now) (values (min (car was) (car now)) (max (cdr was) (cdr now)))] [(or was now) => (lambda (r) (values (car r) (cdr r)))] [else (values 0 -1)]))
  (for ([i (in-range first-page (add1 last-page))] #:when (words-now l i)) (repaint! l i)))
(define (select-all! l) (select! l '(0 . 0) (cons (sub1 (count l)) most-letters)))

(define (on-pages el e)
  (define l (look-of el))
  (define data (element-data el))
  (cond
    [(pinched el e l) #t]
    [(pointer-event? e)
     (define-values (i x y) (point-at l (event-x e) (event-y e)))
     (define words (words-now l i))
     (case (event-type e)
       [(pointer-down)
        (cond
          [(eq? (pointer-event-button e) 'left)
           (define link (and (= (pointer-event-clicks e) 1) (null? (event-mods e)) (link-at l i x y)))
           (pdf-claim-press! el)
           (when (look-at-link l) (go-to-link! l #f))
           (hash-set! data 'link link)
           (hash-set! data 'began (cons (event-x e) (event-y e)))
           (cond
             [(not words) (select! l #f #f)]
             [else
              (define place (words-place-at words x y))
              (define range (case (pointer-event-clicks e) [(1) (cons place place)] [(2) (words-word-at words place)] [else (words-line-at words place)]))
              (if (and (equal? (event-mods e) '(shift)) (look-from l))
                  (select! l (look-from l) (cons i place))
                  (select! l (cons i (car range)) (cons i (cdr range))))])
           #t]
          [else #f])]
       [(pointer-move)
        (cond
          [(hash-ref data 'began #f)
           => (lambda (began)
           (when (> (max (abs (- (event-x e) (car began))) (abs (- (event-y e) (cdr began)))) 3)
             (hash-set! data 'link #f)
             (select-to! l (event-x e) (event-y e))
             (define follows? (hash-ref data 'drag #f))
             (hash-set! data 'drag (cons (event-x e) (- (event-y e) (scroll-area-offset (look-scroll l)))))
             (unless follows? (follow-drag! l data)))
           #t)]
          [else (hover! l (let ([k (link-at l i x y)]) (and k (match (pdf-link-target (car k)) [(list 'address s) s] [_ #f])))) #f])]
       [(pointer-up)
        (define link (hash-ref data 'link #f))
        (hash-remove! data 'link)
        (hash-remove! data 'began)
        (hash-remove! data 'drag)
        (when link (follow! l i link))
        #f]
       [(pointer-leave) (hover! l #f) #f]
       [else #f])]
    [else #f]))
(define (select-to! l x y)
  (define-values (i px py) (point-at l x y))
  (define words (words-now l i))
  (when (and words (look-from l)) (select! l (look-from l) (cons i (words-place-at words px py)))))
;; While the pointer is held past the edge of the view the pages go on, also when it does not move. data's drag: where it is, down from the top of the view.
(define drag-ms 40)
(define (follow-drag! l data)
  (define at (hash-ref data 'drag #f))
  (when at
    (define offset (scroll-area-offset (look-scroll l)))
    (define high (cdr (look-room l)))
    (define over (cond [(< (cdr at) 0) (max -60 (cdr at))] [(> (cdr at) high) (min 60 (- (cdr at) high))] [else 0]))
    (cond
      [(zero? over) (hash-remove! data 'drag)]
      [else
       (scroll-area-scroll-to! (look-scroll l) (+ offset over))
       (select-to! l (car at) (+ (scroll-area-offset (look-scroll l)) (cdr at)))
       (void (call-after drag-ms (lambda () (follow-drag! l data))))])))
(define (pinched el e l)
  (zoom-behavior el e (lambda (by)
             (set-look-fit! l #f)
             (define-values (y x) (values (scroll-area-offset (look-scroll l)) (scroll-area-offset-x (look-scroll l))))
             (place! l (max smallest-zoom (min largest-zoom (* by (pages-placed-zoom (look-placed l))))) (- (event-x e) x) (- (event-y e) y)))))
(define (hover! l address) (unless (equal? address (look-hover l)) (set-look-hover! l address) (run-callback! (frame-of l) 'on-hover address)))
(define (follow! l i link)
  (match (pdf-link-target (car link))
    [(list 'place page top) (keep-place! l) ((look-leaving! l)) (go-to-link! l #f) (go! l page (shown-pdf-down (look-shown l) page top))]
    [target ((look-follow-link! l) (words-in-link l i link) (and (pair? target) (second target)))]))

(define (go! l page [top #f])
  (define y (max 0 (offset-of l page (or top 0))))
  (set-look-gone! l (cons page #f))
  (if (look-next l)
      (set-look-next! l (cons y (cdr (look-next l))))    ; the pages are still to be laid out at another zoom
      (scroll-area-scroll-to! (look-scroll l) y)))
(define above 12)                    ; units that show above what is gone to
(define (offset-of l page down)      ; down: points
  (define p (look-placed l))
  (- (+ (vector-ref (pages-placed-tops p) page) (* (points l) (max 0 (min down (cdr (vector-ref (pages-placed-sizes p) page)))))) above))

;; ---- where it stands, for the next time ---------------------------------------------------------------

(define (place-now l)
  (define p (look-placed l))
  (define y (+ (scroll-area-offset (look-scroll l)) above))
  (define page (page-at p y))
  (list page (max 0 (inexact->exact (round (/ (- y (vector-ref (pages-placed-tops p) page)) (points l))))) (or (look-fit l) (exact-round (* (pages-placed-zoom p) whole-zoom)))))
(define whole-zoom 10000)            ; what is kept is whole numbers
(define (keep-place! l)
  (define now (place-now l))
  (unless (equal? now (look-place l))
    (set-look-place! l now)
    ((look-keep! l) now)))

;; ---- after each frame ---------------------------------------------------------------------------------

(define-values (most-tiles most-pages-rough most-pages-words) (values (* 32 1024 1024) 60 60))
(define (look! l)
  (unless (eq? (look-turns l) (shown-pdf-turns (look-shown l))) (turned! l))
  (define p (look-placed l))
  (when (and (look-room l) (not (look-next l)))
    (define-values (offset across) (values (scroll-area-offset (look-scroll l)) (scroll-area-offset-x (look-scroll l))))
    (define-values (w h) (values (car (look-room l)) (cdr (look-room l))))
    (define-values (from to) (pages-between p offset (+ offset h)))
    ;; The page in the middle; but a short one at the end cannot get there, so the page that was gone to is the one until the pages move.
    (define page
      (match (look-gone l)
        [(cons i at) #:when (and (<= from i to) (or (not at) (= at offset))) (set-look-gone! l (cons i offset)) i]
        [_ (set-look-gone! l #f) (page-at p (+ offset (/ h 2)))]))
    (unless (= page (look-page l))
      (set-look-page! l page)
      (run-callback! (frame-of l) 'on-page page))
    (keep-place! l)
    (set-look-clock! l (add1 (look-clock l)))
    (define pages (for/list ([i (in-range from (add1 to))]) i))
    (define near (filter (lambda (i) (< -1 i (count l))) (list (add1 to) (sub1 from))))
    (want! l pages near offset across w h)
    (for ([i (in-list pages)]) (say-when-late! l i) (need-words! l i))
    (keep-few! (look-rough l) (append pages near) most-pages-rough)
    (keep-few! (look-words l) pages most-pages-words)))
(define (keep-few! kept wanted most)
  (when (> (hash-count kept) most) (for ([i (in-list (hash-keys kept))] #:unless (memv i wanted)) (hash-remove! kept i))))

;; A page that has no picture after a while says so. Sooner would only flicker.
(define late-ms 500)
(define (say-when-late! l i)
  (unless (or (hash-ref (look-rough l) i #f) (hash-has-key? (look-late l) i))
    (hash-set! (look-late l) i #f)
    (void (call-after late-ms (lambda () (when (hash-has-key? (look-late l) i) (hash-set! (look-late l) i #t) (repaint! l i)))))))

;; Areas by the keys they are kept under: (list page 'rough), or (list page scale x y w h).
(define (want! l pages near offset across w h)
  (define b (look-backing l))
  (define wide (size-w (element-size (look-pages l))))
  (define (lacks-rough i) (if (or (hash-ref (look-rough l) i #f) (hash-ref (look-failed l) (list i 'rough) #f)) '() (list (list i 'rough))))
  (define (lacking i)
    (define-values (scale pw ph) (drawn-size l i))
    (define-values (left top) (values (quotient (- wide (page-width (look-placed l) i)) 2) (vector-ref (pages-placed-tops (look-placed l)) i)))
    (for*/list ([t (in-list (if (<= (max pw ph) most-rough) (list (list 0 0 pw ph)) (tiles-between pw ph (* b (- across left)) (* b (- offset top)) (* b (- (+ across w) left)) (* b (- (+ offset h) top)))))]
                [key (in-value (list* i scale t))]
                [kept (in-value (hash-ref (look-tiles l) key #f))]
                #:unless (begin (when kept (hash-set! (look-tiles l) key (cons (car kept) (look-clock l)))) (or kept (hash-ref (look-failed l) key #f))))
      key))
  (define wanted (append (append-map lacks-rough pages) (append-map lacking pages) (append-map lacks-rough near)))
  (unless (equal? wanted (look-wanted l))
    (set-look-wanted! l wanted)
    (define areas (for/list ([key (in-list wanted)]) (cons (area-of l key) key)))
    (define turns (look-turns l))
    (shown-pdf-draw! (look-shown l) (map car areas) (lambda (a picture) (define key (cdr (assoc a areas))) (when (eqv? (turn-of l (car key)) (hash-ref turns (car key) 0)) (drawn! l key picture))))))
(define (area-of l key)
  (match key
    [(list i 'rough)
     (define s (vector-ref (pages-placed-sizes (look-placed l)) i))
     (define scale (/ most-rough (max (car s) (cdr s))))
     (pdf-area i scale 0 0 (max 1 (exact-ceiling* (* scale (car s)))) (max 1 (exact-ceiling* (* scale (cdr s)))) (turn-of l i))]
    [(list i scale x y w h) (pdf-area i scale x y w h (turn-of l i))]))
(define (drawn! l key picture)
  (define i (car key))
  (set-look-wanted! l (remove key (look-wanted l)))
  (when (eq? (second key) 'rough) (hash-remove! (look-late l) i))
  (cond [(not picture) (hash-set! (look-failed l) key #t)]
        [(eq? (second key) 'rough) (hash-set! (look-rough l) i picture)]
        [else (hash-set! (look-tiles l) key (cons picture (look-clock l))) (fewer-tiles! l)])
  (repaint! l i))
(define (pixels-of key) (* (list-ref key 4) (list-ref key 5)))
(define (fewer-tiles! l)
  (define tiles (look-tiles l))
  (define all (for/sum ([key (in-hash-keys tiles)]) (pixels-of key)))
  (when (> all most-tiles)
    ;; the longest out of view first; never one that is in view
    (for/fold ([all all]) ([key (in-list (sort (hash-keys tiles) < #:key (lambda (k) (cdr (hash-ref tiles k)))))]
                           #:break (or (<= all (* 3/4 most-tiles)) (>= (cdr (hash-ref tiles key)) (look-clock l))))
      (hash-remove! tiles key)
      (- all (pixels-of key)))))

;; The words of a page and its links, asked for once it is in view.
(define (need-words! l i [then void])
  (define s (look-shown l))
  (cond
    [(words-now l i) (then)]
    [(eq? (hash-ref (look-words l) i #f) 'asked) (unless (eq? then void) (call-soon (lambda () (need-words! l i then))))]
    [else
     (hash-set! (look-words l) i 'asked)
     (define turn (turn-of l i))
     (shown-pdf-read-page! s i turn
                           (lambda (words links)
                             (cond
                               [(eqv? turn (turn-of l i))
                                (hash-set! (look-words l) i words)
                                (hash-set! (look-links l) i links)
                                (repaint! l i)
                                (invalidate! (sheet l i) '(accessibility))
                                (then)]
                               ;; it was turned meanwhile, and is asked for anew
                               [(not (eq? then void)) (need-words! l i then)])))]))

;; ---- Copy and Find --------------------------------------------------------------------------------------

(define (pdf-view-copy! el)
  (define l (look-of el))
  (define-values (a b) (in-order l))
  (when (and a (not (equal? a b)))
    (define s (look-shown l))
    (start-work
     (lambda ()
       (define words
         (string-join (for/list ([i (in-range (car a) (add1 (car b)))])
                        (define text (shown-pdf-text s i))
                        (define n (string-length text))
                        (define from (min n (if (= i (car a)) (cdr a) 0)))
                        (substring text from (max from (min n (if (= i (car b)) (cdr b) n)))))
                      "\n"))
       (unless (string=? words "") (call-soon (lambda () (set-clipboard-text! words))))))
    (void)))

(define (pdf-view-find! el words case? tell)
  (define l (look-of el))
  (define old (hash-keys (look-matches l)))
  (define mine (gensym))
  (set-look-searching! l mine)
  (set-look-matches! l (hash))
  (set-look-match! l #f)
  (set-look-tell! l tell)
  (for ([i (in-list old)]) (repaint! l i))
  (cond
    [(string=? (string-trim words) "") (tell #f 0 #t)]
    [else
     (define s (look-shown l))
     (define n (count l))
     (define from (look-page l))
     (start-work
      (lambda ()
        (for ([k (in-range n)] #:break (not (eq? (look-searching l) mine)))
          (define i (modulo (+ from k) n))
          (define found (words-find (shown-pdf-text s i) words #:case? case?))
          (define done? (= k (sub1 n)))
          (when (or (pair? found) done?)
            (call-soon (lambda () (when (eq? (look-searching l) mine) (found! l i found done?)))))
          ;; the window has its turn between two pages
          (sleep 0))))
     (void)]))
(define (found! l i found done?)
  (when (pair? found)
    (set-look-matches! l (hash-set (look-matches l) i found))
    (repaint! l i)
    (unless (look-match l) (go-to-match! l (cons i 0))))
  (hash-set! (element-data (look-pages l)) 'done? done?)
  (tell-found! l))
(define (tell-found! l)
  (define-values (all at) (values (look-matches l) (look-match l)))
  (define which (and at (+ 1 (cdr at) (for/sum ([(i found) (in-hash all)] #:when (< i (car at))) (length found)))))
  ((look-tell l) which (for/sum ([found (in-hash-values all)]) (length found)) (hash-ref (element-data (look-pages l)) 'done? #f)))
(define (go-to-match! l at)
  (define was (look-match l))
  (set-look-match! l at)
  (when was (repaint! l (car was)))
  (repaint! l (car at))
  (need-words! l (car at)
               (lambda ()
                 (when (equal? (look-match l) at)
                   (define range (list-ref (hash-ref (look-matches l) (car at)) (cdr at)))
                   (define boxes (words-boxes (words-now l (car at)) (car range) (cdr range)))
                   (when (pair? boxes) (show-box! l (car at) (first boxes)))))))
;; Scrolls only when it is out of view.
(define (show-box! l i b)
  (define by (points l))
  (define y (+ (vector-ref (pages-placed-tops (look-placed l)) i) (* by (second b))))
  (define x (+ (quotient (- (size-w (element-size (look-pages l))) (page-width (look-placed l) i)) 2) (* by (first b))))
  (define-values (offset across) (values (scroll-area-offset (look-scroll l)) (scroll-area-offset-x (look-scroll l))))
  (define-values (w h) (values (car (look-room l)) (cdr (look-room l))))
  (define (toward at from room far) (if (<= (+ from 20) at (- (+ from room) far)) from (max 0 (- at (/ room 3)))))
  (scroll-area-scroll-to! (look-scroll l) (toward y offset h 40) (toward x across w 80)))
(define (pdf-view-find-next! el back?)
  (define l (look-of el))
  (define all (for*/list ([i (in-list (sort (hash-keys (look-matches l)) <))] [n (in-range (length (hash-ref (look-matches l) i)))]) (cons i n)))
  (define at (and (look-match l) (index-of all (look-match l))))
  (when at
    (go-to-match! l (list-ref all (modulo ((if back? sub1 add1) at) (length all))))
    (tell-found! l)))


;; ---- the view ---------------------------------------------------------------------------------------

;; The element, which takes the keyboard. on-page: the page in the middle, from 0. on-hover: where the link goes that is under the pointer, or that the keyboard is at, in words for that
;; one, or #f. left: where it begins, and what keep! is told as it changes: (list page down zoom), down the page in points, and 'width, 'page or a whole number. leaving!: before a
;; link of the file's own is followed. follow-link!: is given the words of any other and its address, or #f.
;; (pdf-view-go! el page [top]): top in points. (pdf-view-zoom! el to): 'in, 'out, 'width, 'page or a number, 1 for the size on paper. (pdf-view-find! el words case? tell): marks them
;; everywhere, goes to the first from here on, and calls (tell which how-many done?) as pages are read.
(define (pdf-view s #:left [kept #f] #:keep! [keep! void] #:leaving! [leaving! void] #:follow-link! [follow-link! void] #:on-page [on-page void] #:on-zoom [on-zoom void] #:on-hover [on-hover void] #:name [name "PDF file"] #:grow [grow 1])
  (define sheets (for/vector ([i (in-range (shown-pdf-count s))]) (pdf-sheet i)))
  (define pages (apply pdf-pages (vector->list sheets)))
  (define scroll (scroll-area #:scroll 'both #:grow 1 pages))
  ;; the file may have changed since
  (define left
    (match kept
      [(list (? exact-nonnegative-integer? page) (? exact-nonnegative-integer? _) (or 'width 'page (? exact-positive-integer? _))) #:when (< page (vector-length sheets)) kept]
      [_ '(0 0 width)]))
  (define zoom (match (third left) [(? symbol? fit) fit] [n (/ n whole-zoom)]))
  (define l (look s pages scroll (place-pages (shown-pdf-sizes s) (if (symbol? zoom) 1 (max smallest-zoom (min largest-zoom zoom)))) (and (symbol? zoom) zoom) #f #f 1 (make-hasheqv) (make-hasheqv) (make-hash) 0 (make-hash) '() (make-hasheqv) (make-hasheqv) #f #f (hash) #f #f void 0 #f #f left #f (shown-pdf-turns s) #f keep! leaving! follow-link!))
  (define el (pdf-frame scroll #:name name #:grow grow #:on-page on-page #:on-zoom on-zoom #:on-hover on-hover))
  (for ([e (in-vector sheets)]) (hash-set! (element-data e) 'look l))
  (hash-set! (element-data pages) 'look l)
  (hash-set! (element-data pages) 'sheets sheets)
  (hash-set! (element-data pages) 'frame el)
  (hash-set! (element-data el) 'look l)
  (while-attached! el
    (lambda ()
      (unless (symbol? zoom) (run-callback! el 'on-zoom (pages-placed-zoom (look-placed l))))
      (define stop (pdf-each-frame! el (lambda () (look! l))))
      (lambda ()
        (stop)
        (set-look-searching! l #f)
        (hash-remove! (element-data pages) 'drag)
        (set-look-wanted! l '())
        (shown-pdf-draw! s '() void)
        (for ([kept (in-list (list (look-rough l) (look-late l) (look-tiles l) (look-words l)))]) (hash-clear! kept)))))
  el)
(define (pdf-view-go! el page [top #f]) (go! (look-of el) (max 0 (min page (sub1 (count (look-of el))))) top))
(define (pdf-view-turn! el by)        ; the page that shows: whether that can be done
  (define l (look-of el))
  (and (shown-pdf-turn! (look-shown l) (look-page l) by) (begin (set-look-gone! l (cons (look-page l) #f)) (turned! l) #t)))
(define (pdf-view-page el) (look-page (look-of el)))
(define (pdf-view-selected? el) (let-values ([(a b) (in-order (look-of el))]) (and a (not (equal? a b)))))
(define (pdf-view-zoom! el to)
  (define l (look-of el))
  (set-look-fit! l (and (memq to '(width page)) to))
  (define now (pages-placed-zoom (look-placed l)))
  (place! l (case to [(in out) (next-zoom now to)] [(width page) (if (look-room l) (fitted l) now)] [else (max smallest-zoom (min largest-zoom to))])))
