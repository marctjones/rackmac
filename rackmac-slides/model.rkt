#lang racket/base
;; The slide model (rackmac#740; design "Format libraries, shared models, one editor per model", layer
;; 2): a deck of slides, each a few frames placed on a page in points. A text frame and a slide's
;; speaker notes hold a rackmac-flow document, so everything that works on flowing text (find, word
;; count, spelling, the text renderer) works inside a slide.
;;
;; Builds are data: a block of a frame's document whose attrs have 'step n appears at build step n
;; (from 1); a block with no step shows from the start. A slide's step count is the highest step any of
;; its blocks has, so a slide with no builds has 0 steps.
;;
;; A frame's box is a rect in points, or #f when the slide's layout places it (layout.rkt): a Markdown
;; deck says what is on a slide, not where, and the layout decides.
(require racket/list racket/contract/base "../rackmac-flow/main.rkt")

(provide
 (struct-out deck) (struct-out slide) (struct-out frame) (struct-out rect)
 (contract-out
  [slide-layouts (listof symbol?)]
  [frame-kinds (listof symbol?)]
  [deck-sizes (listof (cons/c string? (cons/c (>/c 0) (>/c 0))))]
  [deck-size (-> string? (or/c #f (cons/c (>/c 0) (>/c 0))))]
  [make-deck (->* ((listof slide?)) (#:size (cons/c (>/c 0) (>/c 0)) #:theme symbol?
                                     #:meta (hash/c symbol? any/c #:immutable #t))
                  deck?)]
  [deck-problems (-> deck? (listof string?))]
  [deck-slide (-> deck? exact-nonnegative-integer? (or/c #f slide?))]
  [deck-slide-index (-> deck? exact-nonnegative-integer? (or/c #f exact-nonnegative-integer?))]
  [deck-fresh-id (-> deck? exact-nonnegative-integer?)]
  [slide-steps (-> slide? exact-nonnegative-integer?)]
  [block-step (-> block? exact-nonnegative-integer?)]
  [doc-at-step (-> flow-doc? exact-nonnegative-integer? flow-doc?)]
  [slide-title (-> slide? string?)]
  [slide-text (-> slide? string?)]
  [deck-text (-> deck? string?)]
  [text-frame? (-> frame? boolean?)]))

;; width, height: the page in points. theme: a theme's name. slides: in order. meta: an immutable hasheq
;; ('title, 'paginate, 'header, 'footer, 'class ...: what the source format said about the whole deck).
(struct deck (width height theme slides meta) #:transparent)
;; id: unique within the deck. layout: one of slide-layouts. frames: in drawing order. notes: a
;; flow-doc, the speaker notes. attrs: an immutable hasheq ('class, 'background, 'background-image,
;; 'color, 'paginate ...).
(struct slide (id layout frames notes attrs) #:transparent)
;; id: unique within its slide. kind: one of frame-kinds. box: a rect, or #f for the layout's place.
;; content: a flow-doc for a text frame; for an image frame, an image reference (opaque: #746). A 'shape is one that a file
;; draws, with or without words; a 'table holds one flow table. How they look is in attrs (rackmac-pptx/main.rkt says how).
(struct frame (id kind box content attrs) #:transparent)
(struct rect (x y w h) #:transparent)

;;   title          a title, centred, with a subtitle under it
;;   section        a section heading alone
;;   title-content  a title band and one body
;;   two-content    a title band and two bodies side by side (columns)
;;   content        one body filling the slide (no title)
;;   blank          nothing placed by the layout
(define slide-layouts '(title section title-content two-content content blank))
(define frame-kinds '(title subtitle body shape table image))
(define (text-frame? f) (and (memq (frame-kind f) '(title subtitle body shape table)) #t))

(define deck-sizes '(("16:9" . (960 . 540)) ("4:3" . (960 . 720))))
(define (deck-size name) (let ([e (assoc name deck-sizes)]) (and e (cdr e))))

(define (make-deck slides #:size [size (deck-size "16:9")] #:theme [theme 'default] #:meta [meta (hasheq)])
  (define d (deck (car size) (cdr size) theme slides meta))
  (define problems (deck-problems d))
  (unless (null? problems) (raise-arguments-error 'make-deck (car problems) "problems" problems))
  d)

(define (deck-problems d)
  (define ids (map slide-id (deck-slides d)))
  (append
   (if (= (length ids) (length (remove-duplicates ids))) '() (list "a slide id is used twice"))
   (for*/list ([s (in-list (deck-slides d))]
               [p (in-list (append
                            (if (memq (slide-layout s) slide-layouts) '() (list "its layout is not one of slide-layouts"))
                            (let ([fids (map frame-id (slide-frames s))])
                              (if (= (length fids) (length (remove-duplicates fids))) '() (list "a frame id is used twice")))
                            (for*/list ([f (in-list (slide-frames s))]
                                        #:when (and (text-frame? f) (not (flow-doc? (frame-content f)))))
                              "a text frame does not hold a flow document")
                            (for*/list ([f (in-list (slide-frames s))]
                                        #:when (text-frame? f)
                                        [q (in-list (flow-doc-problems (frame-content f)))])
                              q)
                            (map (lambda (q) (string-append "notes: " q)) (flow-doc-problems (slide-notes s)))))])
     (format "slide ~a: ~a" (slide-id s) p))))

(define (deck-slide d id) (findf (lambda (s) (= (slide-id s) id)) (deck-slides d)))
(define (deck-slide-index d id) (index-where (deck-slides d) (lambda (s) (= (slide-id s) id))))
(define (deck-fresh-id d) (add1 (for/fold ([m -1]) ([s (in-list (deck-slides d))]) (max m (slide-id s)))))

(define (block-step b) (let ([s (hash-ref (node-attrs b) 'step 0)]) (if (exact-nonnegative-integer? s) s 0)))

(define (doc-steps d)
  (for/fold ([m 0]) ([b (in-list (flow-doc-blocks d))]) (max m (block-step b))))

(define (slide-steps s)
  (for/fold ([m 0]) ([f (in-list (slide-frames s))] #:when (text-frame? f)) (max m (doc-steps (frame-content f)))))

;; The document as it shows at build step k: the blocks whose step is at most k.
(define (doc-at-step d k)
  (struct-copy flow-doc d [blocks (filter (lambda (b) (<= (block-step b) k)) (flow-doc-blocks d))]))

(define (slide-title s)
  (define t (findf (lambda (f) (eq? (frame-kind f) 'title)) (slide-frames s)))
  (if t (flow-text (frame-content t)) ""))

;; The slide's text, frames in order then the notes: what find and word count read.
(define (slide-text s)
  (define parts (append (for/list ([f (in-list (slide-frames s))] #:when (text-frame? f)) (flow-text (frame-content f)))
                        (list (flow-text (slide-notes s)))))
  (let loop ([ps (filter (lambda (p) (not (string=? p ""))) parts)] [acc ""])
    (cond [(null? ps) acc]
          [(string=? acc "") (loop (cdr ps) (car ps))]
          [else (loop (cdr ps) (string-append acc "\n" (car ps)))])))

(define (deck-text d)
  (let loop ([ss (deck-slides d)] [acc '()])
    (if (null? ss) (apply string-append (add-between (reverse acc) "\n\n"))
        (loop (cdr ss) (cons (slide-text (car ss)) acc)))))

(define (add-between xs sep)
  (if (or (null? xs) (null? (cdr xs))) xs (cons (car xs) (cons sep (add-between (cdr xs) sep)))))

(module+ test
  (require rackunit)
  (define (p id s #:step [step #f]) (para id (if step (hasheq 'step step) (hasheq)) 'body (list (run s no-marks))))
  (define (doc . bs) (make-flow-doc bs))
  (define s1 (slide 1 'title-content
                    (list (frame 1 'title #f (doc (p 1 "Agenda")) (hasheq))
                          (frame 2 'body #f (doc (p 1 "one") (p 2 "two" #:step 1) (p 3 "three" #:step 2)) (hasheq)))
                    (doc (p 1 "Say hello")) (hasheq)))
  (define d (make-deck (list s1)))
  (check-equal? (slide-steps s1) 2)
  (check-equal? (flow-text (doc-at-step (frame-content (cadr (slide-frames s1))) 1)) "one\ntwo")
  (check-equal? (slide-title s1) "Agenda")
  (check-equal? (deck-text d) "Agenda\none\ntwo\nthree\nSay hello")
  (check-equal? (deck-fresh-id d) 2)
  (check-exn #rx"used twice" (lambda () (make-deck (list s1 s1)))))
