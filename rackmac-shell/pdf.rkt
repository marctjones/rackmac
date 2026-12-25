#lang racket/base
;; `(require rackmac/pdf)` in a part with (view elements): a PDF file as pages to look at, and the element that shows them (docs/PDF.md). Nothing here reads PDF:
;; a program kept apart does (pdf-program.rkt), and its answers come from rackmac-pdf.
;;
;; A page is an element. What is drawn of it is a rough picture of the whole page, made once, and over it sharp tiles for what is in view. Painting takes what there is and
;; asks for nothing: after each frame look! sees what is in view and lacking, and says so to the file, which forgets what it was told before.
(require racket/contract/base racket/list racket/match racket/math racket/string
         (only-in "../rally/rally/main.rkt" call-after call-soon scroll-area scroll-area-offset scroll-area-offset-x scroll-area-scroll-to! set-clipboard-text! while-attached!)
         (only-in "../rally/rally/draw.rkt" draw-image-scaled! fill-rect! font gfx-backing-scale pixels->picture stroke-rect! size size-w)
         (only-in "../rally/rally/element.rkt" claim-press! constraints constraints-max-h constraints-max-w constraints-min-w define-element draw-text! edit-event? element-children element-data element-root-of element-size event-mods event-type
                  event-x event-y invalidate! key-event-key key-event? layout-child! place-child! pointer-event-button pointer-event-clicks pointer-event? properties property root-add-frame-hook!
                  root-remove-frame-hook! run-callback! semantics shortcut? takes/c zoom-behavior)
         (only-in "../rackmac-elements/handed.rkt" provide-handed) (only-in "../rackmac-kernel/window.rkt" kernels-own)
         "../rackmac-pdf/main.rkt" "../rackmac-pdf/words.rkt" "pdf-place.rkt" "pdf-program.rkt" (only-in "../rackmac-kernel/main.rkt" make-message) (only-in "entries.rkt" document-link) (only-in "links.rkt" follow-target! link-place) (only-in "../rackmac-kernel/main.rkt" current-workspace view-state-scroll) (only-in "workspace.rkt" change-workspace! message-change update-view! view-of))
(define count/c exact-nonnegative-integer?)
(provide
 shown-pdf? pdf-heading-level pdf-heading-title pdf-heading-page pdf-heading-top
 (contract-out
  ;; It takes its time: for a derived. A string says why the file cannot be shown.
  [read-shown-pdf (-> bytes? (or/c string? shown-pdf?))]
  [shown-pdf-read (-> bytes? (or/c #f shown-pdf?))]             ; what that gave for these very bytes, while somebody has them
  [shown-pdf-locked? (-> shown-pdf? boolean?)]                  ; it has a password, which nobody gave yet
  [shown-pdf-count (-> shown-pdf? count/c)]                      ; how many pages; 0 while it is locked
  [shown-pdf-asks-not (-> shown-pdf? (listof (or/c 'copy 'print)))]      ; what its author asks readers not to do. Copy works all the same (docs/PDF.md, section 3)
  ;; Both wait for the program. A page's text, "" where it has none or cannot be read; and the headings, which may be none.
  [shown-pdf-text (-> shown-pdf? count/c string?)]
  [shown-pdf-outline (-> shown-pdf? (listof pdf-heading?))]))
;; (pdf-unlock! shown password answer): tries it, and calls answer with #t, with #f for a wrong one, or with why the file cannot be shown.
;; (pdf-view shown #:view view #:on-page (lambda (i) any) #:on-zoom (lambda (zoom) any) #:on-hover (lambda (address-or-#f) any))
;; -> the element, which takes the keyboard. #:view: the view it is in, for a link out of the file, which opens as links do elsewhere (links.rkt) and only by the person's click: a part cannot
;; open one. on-page: the page in the middle, from 0. on-hover: where the link goes that is under the pointer, or that the keyboard is at, in words for that one. (pdf-view-go! el page [top]): top in points. (pdf-view-zoom! el to): 'in, 'out, 'width, 'page or a number, 1 for the size on paper.
;; (pdf-view-copy! el) puts the selected words on the clipboard. (pdf-view-find! el words case? tell): marks them everywhere, goes to the first from here on, and calls
;; Where the pages stand is kept as the view's scroll, (list 'pdf page down zoom): down the page in points, and 'width, 'page or a number. So it comes back with the session and with a closed tab.
;; (tell which how-many done?) as pages are read; which is #f while there is none. (pdf-view-find-next! el back?).

;; ---- reading ----------------------------------------------------------------------------------------

;; sizes: of the pages, #f while it is locked. asks-not: as of the last time it was opened, since the owner's password lifts it. texts: of each page, or #f before it was asked for; any thread may put one there.
(struct shown-pdf (file [sizes #:mutable] [texts #:mutable] [asks-not #:mutable]))
(define home (current-custodian))         ; the program outlives the task that reads the file
(define (opened! s answer)
  (match answer
    [(pdf-opened sizes asks-not) (set-shown-pdf-asks-not! s asks-not) (set-shown-pdf-texts! s (make-vector (vector-length sizes) #f)) (set-shown-pdf-sizes! s sizes) s]
    ['password s]
    [trouble (trouble-words trouble)]))
(define (trouble-words t)
  (case t
    [(damaged) "This file cannot be read. It is damaged, or it is not a PDF file."]
    [(unsupported) "This file is protected or written in a way that Rackmac cannot read."]
    [(too-large) "This file is too large for Rackmac to show."]
    [else "This file cannot be shown. What reads PDF files stopped while it was at it. Rackmac and the file are as they were."]))
(define most-bytes (* 500 1024 1024))
(define read-shown-pdf
  (kernels-own
   (lambda (bytes)
     (define start (pdf-program))
     (cond [(string? start) start]
           [(> (bytes-length bytes) most-bytes) (trouble-words 'too-large)]
           [else (define file (parameterize ([current-custodian home]) (make-pdf-file bytes start)))
                 (define s (opened! (shown-pdf file #f #f '()) (pdf-file-open file)))
                 (when (shown-pdf? s) (hash-set! read-ones bytes (make-ephemeron bytes s)))
                 s]))))
(define read-ones (make-weak-hasheq))
(define (shown-pdf-read bytes) (let ([e (hash-ref read-ones bytes #f)]) (and e (ephemeron-value e))))
(define (shown-pdf-locked? s) (not (shown-pdf-sizes s)))
(define (shown-pdf-count s) (let ([sizes (shown-pdf-sizes s)]) (if sizes (vector-length sizes) 0)))
(define (words-of s i)          ; waits
  (define w (or (pdf-file-words (shown-pdf-file s) i) (pdf-words "" #())))
  (vector-set! (shown-pdf-texts s) i (pdf-words-text w))
  w)
(define shown-pdf-text (kernels-own (lambda (s i) (or (vector-ref (shown-pdf-texts s) i) (pdf-words-text (words-of s i))))))
(define shown-pdf-outline (kernels-own (lambda (s) (if (shown-pdf-locked? s) '() (or (pdf-file-outline (shown-pdf-file s)) '())))))
;; On a thread, since it waits; then is called on the window's.
(define (apart work then) (void (parameterize ([current-custodian home]) (thread (lambda () (define v (work)) (call-soon (lambda () (then v))))))))
(define (pdf-unlock! s password answer)
  (apart (lambda () (pdf-file-open (shown-pdf-file s) password))
         (lambda (v) (answer (cond [(eq? v 'password) #f] [else (let ([now (opened! s v)]) (if (string? now) now #t))])))))

;; ---- what a view knows ------------------------------------------------------------------------------

;; Only the window's thread uses it. fit: 'width, 'page or #f. next: where to scroll once the pages are laid out again, (cons y x), or #f. backing: device pixels to a unit.
;; rough: page -> picture. tiles: key -> (cons picture when last in view), pixels of them in all. failed: keys of what cannot be drawn. wanted: what was asked last.
;; at-link: the link that the keyboard is at, (list* page link box), or #f. view: its name. left: where it was when it closed, or the start, until it is there. place: where it is, as the workspace has it or is about to.
;; late: page -> whether it is known to take long, once its first picture was asked for. words, links: page -> what there is, or 'asked. from, to: (cons page place) of the selection, or #f. matches: page -> places, searching: which search is on, match: (cons page n) or #f.
(struct look (shown pages scroll [placed #:mutable] [fit #:mutable] [next #:mutable] [room #:mutable] [backing #:mutable]
                    rough late tiles [clock #:mutable] failed [wanted #:mutable] words links [from #:mutable] [to #:mutable]
                    [matches #:mutable] [searching #:mutable] [match #:mutable] [tell #:mutable] [page #:mutable] [hover #:mutable]
                    [at-link #:mutable] view [left #:mutable] [place #:mutable]) #:authentic)
(define (look-of el) (hash-ref (element-data el) 'look))
(define (count l) (shown-pdf-count (look-shown l)))
(define (sheet l i) (list-ref* (look-pages l) i))
(define (list-ref* pages i) (vector-ref (hash-ref (element-data pages) 'sheets) i))
(define (repaint! l i) (invalidate! (sheet l i) '(paint)))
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
  #:properties (properties [index 0 #:contract count/c])
  #:content 'index
  #:intrinsic (lambda (el) (let ([l (look-of el)]) (size (page-width (look-placed l) (property el 'index)) (page-height (look-placed l) (property el 'index)))))
  #:paint paint-sheet
  #:semantics (lambda (el)
                (define l (look-of el))
                (define i (property el 'index))
                (semantics #:role 'label #:name (format "Page ~a of ~a" (add1 i) (count l)) #:text (lambda () (or (vector-ref (shown-pdf-texts (look-shown l)) i) "")))))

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
  #:properties (properties [on-page void #:contract (takes/c (-> count/c any))]
                           [on-zoom void #:contract (takes/c (-> real? any))]
                           [on-hover void #:contract (takes/c (-> (or/c #f string?) any))])
  #:intrinsic (lambda (_el) (size 60 60))
  #:layout (lambda (el c)
             (define l (look-of el))
             (define scroll (look-scroll l))
             (define-values (w h) (values (constraints-max-w c) (constraints-max-h c)))
             (unless (equal? (look-room l) (cons w h))
               (set-look-room! l (cons w h))
               (when (look-fit l) (place! l (fitted l))))
             (match (look-left l)
               [(list _ page down _) (set-look-next! l (cons (max 0 (offset-of l page down)) 0)) (set-look-left! l #f)]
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
  (define sizes (shown-pdf-sizes (look-shown l)))
  (define widest (for/fold ([a (vector-ref sizes 0)]) ([b (in-vector sizes)]) (cons (max (car a) (car b)) (cdr a))))
  ;; for the bar at the side
  (fitting-zoom (if (eq? (look-fit l) 'width) widest (vector-ref sizes (look-page l))) (look-fit l) (- w 10) h))
;; Another zoom, with what is in the middle of the view staying there; or at x and y of the view, and the point of the pages that is to be there.
(define (place! l zoom [at-x #f] [at-y #f])
  (define old (look-placed l))
  (unless (= zoom (pages-placed-zoom old))
    (define new (place-pages (pages-placed-sizes old) zoom))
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
    (for ([s (in-list (element-children (look-pages l)))]) (invalidate! s '(measure paint)))
    (call-soon (lambda () (run-callback! (frame-of l) 'on-zoom zoom)))))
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
       [(and (shortcut? e) (null? (remq* '(meta control) mods))) (case key [(#\c) (edit! 'copy)] [(#\a) (edit! 'select-all)] [else #f])]
       [(and (equal? mods '(shift)) (eqv? key #\space)) (by (- view))]
       [(and (eq? key 'tab) (null? (remq* '(shift) mods))) (next-link! l (pair? mods))]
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
  (define goes (match (pdf-link-target (car link)) [(list 'place page _) (format "page ~a" (add1 page))] [(list 'address s) s] [_ "something that Rackmac does not open"]))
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
           (claim-press! el)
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
    [(list 'place page top) (go-to-link! l #f) (go! l page top)]
    [target ((hash-ref (element-data (look-pages l)) 'open!) (words-in-link l i link) (and (pair? target) (second target)))]))

(define (go! l page [top #f])
  (define y (max 0 (offset-of l page (or top 0))))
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
  (list 'pdf page (max 0 (exact-round (/ (- y (vector-ref (pages-placed-tops p) page)) (points l)))) (or (look-fit l) (pages-placed-zoom p))))
;; Where the view was, if that is a place of this file, which may have changed since.
(define (place-left view pages)
  (define v (view-of (current-workspace) view))
  (match (and v (view-state-scroll v))
    [(and place (list 'pdf (? count/c page) (? count/c _) (or 'width 'page (? rational? _)))) #:when (< page pages) place]
    [_ #f]))
(define place-ms 300)                ; once in this time, and not with every step of a scroll
(define (keep-place! l)
  (define now (place-now l))
  (unless (equal? now (look-place l))
    (define waits? (eq? (look-place l) 'waits))
    (set-look-place! l 'waits)
    (unless waits?
      (void (call-after place-ms (lambda ()
                                   (define then (place-now l))
                                   (set-look-place! l then)
                                   (update-view! (look-view l) #:scroll then)))))))

;; ---- after each frame ---------------------------------------------------------------------------------

(define-values (most-tiles most-pages-rough most-pages-words) (values (* 32 1024 1024) 60 60))
(define (look! l)
  (define p (look-placed l))
  (when (and (look-room l) (not (look-next l)))
    (define-values (offset across) (values (scroll-area-offset (look-scroll l)) (scroll-area-offset-x (look-scroll l))))
    (define-values (w h) (values (car (look-room l)) (cdr (look-room l))))
    (define-values (from to) (pages-between p offset (+ offset h)))
    (define middle (page-at p (+ offset (/ h 2))))
    (unless (= middle (look-page l))
      (set-look-page! l middle)
      (run-callback! (frame-of l) 'on-page middle))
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
    (pdf-file-draw! (shown-pdf-file (look-shown l)) (map car areas)
                    (lambda (a pixels)
                      ;; on the file's thread, so that the window's has less to do
                      (define picture (and pixels (pixels->picture (pdf-area-w a) (pdf-area-h a) pixels)))
                      (define key (cdr (assoc a areas)))
                      (call-soon (lambda () (drawn! l key picture)))))))
(define (area-of l key)
  (match key
    [(list i 'rough)
     (define s (vector-ref (pages-placed-sizes (look-placed l)) i))
     (define scale (/ most-rough (max (car s) (cdr s))))
     (pdf-area i scale 0 0 (max 1 (exact-ceiling* (* scale (car s)))) (max 1 (exact-ceiling* (* scale (cdr s)))))]
    [(list i scale x y w h) (pdf-area i scale x y w h)]))
(define (drawn! l key picture)
  (define i (car key))
  (set-look-wanted! l (remove key (look-wanted l)))
  (when (eq? (second key) 'rough) (hash-remove! (look-late l) i))
  (cond [(not picture) (hash-set! (look-failed l) key #t)]
        [(eq? (second key) 'rough) (hash-set! (look-rough l) i picture)]
        [else (hash-set! (look-tiles l) key (cons picture (look-clock l))) (fewer-tiles! l)])
  (repaint! l i))
(define (pixels-of key) (* (fifth key) (sixth key)))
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
     (apart (lambda () (cons (words-of s i) (or (hash-ref (look-links l) i #f) (pdf-file-links (shown-pdf-file s) i) '())))
            (lambda (v)
              (hash-set! (look-words l) i (car v))
              (hash-set! (look-links l) i (cdr v))
              (repaint! l i)
              (invalidate! (sheet l i) '(accessibility))
              (then)))]))

;; ---- Copy and Find --------------------------------------------------------------------------------------

(define (pdf-view-copy! el)
  (define l (look-of el))
  (define-values (a b) (in-order l))
  (when (and a (not (equal? a b)))
    (define s (look-shown l))
    (apart (lambda ()
             (string-join (for/list ([i (in-range (car a) (add1 (car b)))])
                            (define text (shown-pdf-text s i))
                            (define n (string-length text))
                            (define from (min n (if (= i (car a)) (cdr a) 0)))
                            (substring text from (max from (min n (if (= i (car b)) (cdr b) n)))))
                          "\n"))
           (lambda (words) (unless (string=? words "") (set-clipboard-text! words))))))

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
     (define-values (s n from) (values (look-shown l) (count l) (look-page l)))
     (void
      (parameterize ([current-custodian home])
        (thread
         (lambda ()
           (for ([k (in-range n)] #:break (not (eq? (look-searching l) mine)))
             (define i (modulo (+ from k) n))
             (define found (words-find (shown-pdf-text s i) words #:case? case?))
             (define done? (= k (sub1 n)))
             (when (or (pair? found) done?) (call-soon (lambda () (when (eq? (look-searching l) mine) (found! l i found done?)))))
             ;; the window has its turn between two pages
             (sleep 0))))))]))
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

;; Only an address of the web or of mail: a file from somebody else says nothing of the person's own files.
;; Many files leave out the https:// before www, and other readers follow such a link.
(define (whole-address address) (if (regexp-match? #rx"^(?i:www[.])" address) (string-append "https://" address) address))
(define (open-outside! view words said)
  (define address (and said (whole-address said)))
  (if (and address (eq? (first (link-place address #f)) 'web))
      (follow-target! view (document-link 0 0 address words))
      (change-workspace! (message-change (make-message "This link asks for something that Rackmac does not do for a PDF file." #:level 'warning)))))

;; ---- the view ---------------------------------------------------------------------------------------

(define (pdf-view s #:view view #:on-page [on-page void] #:on-zoom [on-zoom void] #:on-hover [on-hover void] #:name [name "PDF file"] #:grow [grow 1])
  (define sheets (for/vector ([i (in-range (shown-pdf-count s))]) (pdf-sheet i)))
  (define pages (apply pdf-pages (vector->list sheets)))
  (define scroll (scroll-area #:scroll 'both #:grow 1 pages))
  (define left (or (place-left view (vector-length sheets)) '(pdf 0 0 width)))
  (define zoom (fourth left))
  (define l (look s pages scroll (place-pages (shown-pdf-sizes s) (if (symbol? zoom) 1 (max smallest-zoom (min largest-zoom zoom)))) (and (symbol? zoom) zoom) #f #f 1 (make-hasheqv) (make-hasheqv) (make-hash) 0 (make-hash) '() (make-hasheqv) (make-hasheqv) #f #f (hash) #f #f void 0 #f #f view left #f))
  (define el (pdf-frame scroll #:name name #:grow grow #:on-page on-page #:on-zoom on-zoom #:on-hover on-hover))
  (for ([e (in-vector sheets)]) (hash-set! (element-data e) 'look l))
  (hash-set*! (element-data pages) 'look l 'sheets sheets 'frame el 'open! (lambda (words address) (open-outside! view words address)))
  (hash-set! (element-data el) 'look l)
  (while-attached! el
    (lambda ()
      (define root (element-root-of el))
      (unless (symbol? zoom) (run-callback! el 'on-zoom (pages-placed-zoom (look-placed l))))
      (define (hook _root) (look! l))
      (root-add-frame-hook! root hook)
      (lambda ()
        (root-remove-frame-hook! root hook)
        (set-look-searching! l #f)
        (hash-remove! (element-data pages) 'drag)
        (set-look-wanted! l '())
        (pdf-file-draw! (shown-pdf-file s) '() void)
        (for ([kept (in-list (list (look-rough l) (look-late l) (look-tiles l) (look-words l)))]) (hash-clear! kept)))))
  el)
(define (pdf-view-go! el page [top #f]) (go! (look-of el) (max 0 (min page (sub1 (count (look-of el))))) top))
(define (pdf-view-page el) (look-page (look-of el)))
(define (pdf-view-selected? el) (let-values ([(a b) (in-order (look-of el))]) (and a (not (equal? a b)))))
(define (pdf-view-zoom! el to)
  (define l (look-of el))
  (set-look-fit! l (and (memq to '(width page)) to))
  (define now (pages-placed-zoom (look-placed l)))
  (place! l (case to [(in out) (next-zoom now to)] [(width page) (if (look-room l) (fitted l) now)] [else (max smallest-zoom (min largest-zoom to))])))
(provide-handed pdf-view pdf-view-go! pdf-view-zoom! pdf-view-copy! pdf-view-find! pdf-view-find-next! pdf-view-page pdf-view-selected? pdf-unlock!)
