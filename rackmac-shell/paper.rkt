#lang racket/base
;; A text on pages of paper: what a kind of document says of them, as a paper-look (entries.rkt), becomes the page-setup that the text view takes, with the person's
;; own choice between pages and one long page; and the status line says which page the caret is on.
;;
;;   (register! 'text-pages 'letter (lambda (record) (paper-look 794 1123 '(96 96 96 96) 1 1 #f #f '() #f)) #:scope (in-kind 'letter))
;;
;; The procedure is asked again when the document changes, so on every key: it should be quick, and give an equal look while nothing about the pages is another.
;;
;; Text is larger and smaller in pages too: the paper and its margins go with the letters. What a document says in pixels itself, such as an indent or the space between
;; two paragraphs, does not, as Rally's #:zoom leaves out a text on pages, so a page can then end elsewhere than at the usual size.
(require racket/contract/base racket/list
         (only-in "../rally/rally/main.rkt" call-after signal signal-peek signal-ref signal-set!)
         (only-in "../rally/rally/draw.rkt" font-size font-with font? text-size)
         (only-in "../rally/rally/editor.rkt" page-setup sel-range-head selection-main text-view-page-at text-view-page-count text-view-state-of text-view-state-selection)
         (only-in "../rally/rally/text.rkt" empty-property-set property-set-put rich-text string->rope)
         "../rackmac-kernel/main.rkt" "entries.rkt" "look.rkt" "menus.rkt" "settings.rkt" "workspace.rkt")
(provide show-pages show-continuous
         (contract-out
          [paper-in (-> document-record? workspace? view-id? (or/c #f paper-look?))]        ; as the person has chosen; #f for one long page
          [paper-of (-> document-record? workspace? view-id? (or/c #f paper-look?))]        ; whatever the person has chosen: what it is printed on
          ;; Its page-setup, with the letters so much larger than usual, and in which font. For the screen a pixel of the paper is a pixel of the window. #:print? is for paper of the true size.
          ;; count: how many pages there are of all, for one section of several.
          [setup-of (->* (paper-look? (>/c 0) font?) (#:print? boolean? #:count (or/c #f exact-positive-integer?)) any/c)]
          [paper-text-size (-> (>/c 0) font? (>/c 0))]                                      ; the size of a text view's letters on it, as a multiple of that font's
          [sections-for (-> document-record? workspace? view-id? (listof paper-section?))]     ; the parts that are printed on paper of their own; '() for one that has none
          [notes-for (-> document-record? workspace? view-id? list?)]                          ; the mark and the words of each footnote and endnote
          [note-page! (-> view-id? any/c (or/c #f paper-look?) void?)]                      ; the element that shows the text; #f when it is not on pages
          [page-words (-> any/c (or/c #f string?))]))                                       ; what the status line says of a view

(define-registry-kind text-pages
  #:key symbol? #:value (-> document-record? (or/c #f paper-look?)) #:combine 'all #:access '(documents read)
  #:doc "The pages that a text view shows a document on: its paper, margins, headers and footers.")

(define (offered-paper chain record)
  (for/or ([e (in-list (resolve-every 'text-pages chain))])
    (with-handlers ([exn:fail? (lambda (_e) #f)]) ((entry-value e) record))))
(define (paper-in record w view)
  (define chain (scope-chain w (current-registry) view))
  (and (setting-ref 'editor.pages chain) (paper-of record w view)))
(define (paper-of record w view)
  (define its (offered-paper (scope-chain w (current-registry) view) record))
  (and its (room-on? its) its))
;; Less than this holds no word and no line, and the text view takes no such paper.
(define (room-on? p)
  (define-values (top right bottom left) (apply values (paper-look-margins p)))
  (and (>= (- (paper-look-width p) left right) 72) (>= (- (paper-look-height p) top bottom) 72)))

;; ---- which of the two ---------------------------------------------------------------------------------

(add-setting! 'editor.pages boolean? #t "Whether a document that is for paper is shown on its pages."
              (settings-item "Show pages" "A document that is for paper, such as a letter, is shown on its pages, and not as one long page." "Text" 24 'switch))
(define ((applies-when pages?) ctx)
  (define-values (w view record) (values (context-workspace ctx) (context-view ctx) (context-record ctx)))
  (and view record (offered-paper (context-scope ctx) record) (eq? pages? (setting-in-view 'editor.pages w view))))
(define-command (show-pages)
  #:title "Show &Pages" #:help "Shows the document on pages of its own paper, with their headers and footers." #:applies (applies-when #f)
  (set-setting-in-view! 'editor.pages #t (context-view ctx)))
(define-command (show-continuous)
  #:title "Show as &One Long Page" #:help "Shows the document without pages, as wide as the window." #:applies (applies-when #t)
  (set-setting-in-view! 'editor.pages #f (context-view ctx)))
(for ([command (in-list '(show-pages show-continuous))])
  (void (register! 'menu-item command (menu-item (list 'when-it-applies command) 'view 4 10))))

;; ---- as the text view takes it ------------------------------------------------------------------------

;; What a document says of sizes is for letters of 13 pixels (rackmac-parts/wordprocessor/look.rkt). Those of the window can be larger, as the system or the theme has them,
;; and paper does not grow with them.
(define usual-size 13)
(define (paper-text-size larger letters) (/ (* usual-size larger) (font-size letters)))
(define room-round 6)      ; above and below a header, at least

(define (setup-of p larger letters #:print? [print? #f] #:count [count #f])
  (define per-point (if print? 4/3 1))        ; pixels of the text to a point: it is laid out at 96 to the inch, and a point is a 72nd
  (define (scaled n) (/ (* n larger) per-point))
  (define-values (top right bottom left) (apply values (paper-look-margins p)))
  (define high (let-values ([(_w h) (text-size "Xg" (font-with letters #:size usual-size))]) (* h (paper-look-line-spacing p))))
  ;; one with more lines than its margin has room for pushes the text away
  (define (room-for side margin)
    (define lines (for/fold ([n 0]) ([e (in-list (paper-look-edges p))] #:when (eq? (page-edge-side e) side)) (max n (length (page-edge-lines e)))))
    (if (zero? lines) margin (max margin (min (/ (paper-look-height p) 3) (+ (* lines high) (* 2 room-round))))))
  (page-setup #:scale per-point
              #:paper (cons (scaled (paper-look-width p)) (scaled (paper-look-height p)))
              #:margins (map scaled (list (room-for 'header top) right (room-for 'footer bottom) left))
              #:header (edge-of p 'header larger letters count) #:footer (edge-of p 'footer larger letters count)))

;; What stands in a margin of page n of so many. The text view lays each out once for as long as it is given the same one, so they are kept.
(define most-kept 100)
(define (edge-of p side larger letters whole-count)
  (define wide (* larger (- (paper-look-width p) (second (paper-look-margins p)) (fourth (paper-look-margins p)))))
  (define kept (make-hash))
  (and (ormap (lambda (e) (eq? (page-edge-side e) side)) (paper-look-edges p))
       (lambda (n its-count)
         (define count (or whole-count its-count))
         (when (>= (hash-count kept) most-kept) (hash-clear! kept))
         (hash-ref! kept (cons n count) (lambda () (edge-text p side n count wide (font-with letters #:size (* usual-size larger))))))))
(define (edge-text p side n count wide letters)
  (define number (+ n (paper-look-first-number p) -1))
  (define on (cond [(and (= n 1) (paper-look-first-page? p)) 'first] [(and (even? number) (paper-look-even-pages? p)) 'even] [else 'default]))
  (define its (findf (lambda (e) (and (eq? (page-edge-side e) side) (eq? (page-edge-on e) on))) (paper-look-edges p)))
  (and its (formatted (for/list ([line (in-list (page-edge-lines its))]) (line-of line number count wide letters)))))

;; A line as (cons runs align), each run (cons words bold?). A header has no tab stops (rally #521): what stands at the right is moved there by as many spaces as there is
;; room for.
(define (line-of zones number count wide letters)
  (define (said zone)
    (for/list ([r (in-list zone)]) (cons (case (car r) [(page) (number->string number)] [(pages) (number->string count)] [else (car r)]) (cdr r))))
  (define-values (left middle right) (apply values (map said zones)))
  (define (width runs) (for/sum ([r (in-list runs)]) (let-values ([(w _h) (text-size (car r) (if (cdr r) (font-with letters #:weight 'bold) letters))]) w)))
  (define space (width '((" " . #f))))
  (define (gap from to) (list (cons (make-string (max 1 (exact-floor* (/ (- to from) space))) #\space) #f)))
  (cond
    [(and (null? middle) (null? right)) (cons left #f)]
    [(and (null? left) (null? right)) (cons middle 'center)]
    [(and (null? left) (null? middle)) (cons right 'end)]
    [else
     (define with-middle
       (if (null? middle) left (append left (gap (width left) (/ (- wide (width middle)) 2)) middle)))
     (cons (if (null? right) with-middle (append with-middle (gap (width with-middle) (- wide (width right) 1)) right)) #f)]))
(define (exact-floor* n) (inexact->exact (floor n)))

(define (formatted lines)
  (define-values (words properties _at)
    (for/fold ([words '()] [properties empty-property-set] [at 0]) ([line (in-list lines)])
      (define-values (with-line end)
        (for/fold ([ps properties] [at at]) ([r (in-list (car line))])
          (define to (+ at (string-length (car r))))
          (values (if (and (cdr r) (< at to)) (property-set-put ps at to 'bold #t) ps) to)))
      (values (append (list "\n") (reverse (map car (car line))) words)
              (if (cdr line) (property-set-put with-line end (add1 end) 'align (cdr line)) with-line)
              (add1 end))))
  (rich-text (string->rope (apply string-append (reverse words))) properties))

;; ---- for print (printing.rkt) ----------------------------------------------------------------------------

(define-registry-kind paper-sections
  #:key symbol? #:value (-> document-record? (listof paper-section?)) #:combine 'all #:access '(documents read)
  #:doc "The parts of a document that are printed on paper of their own, in order.")
(define-registry-kind paper-notes
  #:key symbol? #:value (-> document-record? (listof (cons/c string? string?))) #:combine 'all #:access '(documents read)
  #:doc "The footnotes and endnotes of a document, which are printed after its text: the mark and the words of each.")
(define ((asked kind) record w view)
  (define e (let ([all (resolve-every kind (scope-chain w (current-registry) view))]) (and (pair? all) (first all))))
  (if e (with-handlers ([exn:fail? (lambda (_e) '())]) ((entry-value e) record)) '()))
(define sections-for (asked 'paper-sections))
(define notes-for (asked 'paper-notes))

;; ---- which page it is ---------------------------------------------------------------------------------

;; The page is asked for a moment after the caret moved, so that a key does not wait for it.
(define places (signal (hasheqv) #:equal? equal?))       ; a view -> what is said of it
(define pause 80)
(define waiting (make-hasheqv))                          ; a view -> what stops the question that waits; the window's thread alone uses it
(define (note-page! view element p)
  ((hash-ref waiting view (lambda () void)))
  (cond
    [p (hash-set! waiting view (call-after pause (lambda () (hash-remove! waiting view) (say! view (words-for element p)))))]
    [else (hash-remove! waiting view) (say! view #f)]))
(define (say! view words)
  (define w (signal-peek workspace-signal))
  (define others (for/hasheqv ([(v said) (in-hash (signal-peek places))] #:when (and (view-of w v) (not (eqv? v view)))) (values v said)))
  (void (signal-set! places (if words (hash-set others view words) others))))
(define (words-for element p)
  (define count (text-view-page-count element))
  (define page (text-view-page-at element (sel-range-head (selection-main (text-view-state-selection (text-view-state-of element))))))
  (define note (paper-look-note p))
  (and page (string-append "Page " (number->string page) (if count (format " of ~a" count) "") (if note (format " (~a)" note) ""))))
(define (page-words view) (hash-ref (signal-ref places) view #f))
