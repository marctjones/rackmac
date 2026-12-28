#lang racket/base
;; A text on pages of paper: what a kind of document says of them, as a paper-look (entries.rkt), becomes the page-setup that the text view takes, with the person's
;; own choice between pages and one long page; and the status line says which page the caret is on.
;;
;;   (register! 'text-pages 'letter (lambda (record) (paper-look 794 1123 '(96 96 96 96) 1 1 #f #f '() #f 'both)) #:scope (in-kind 'letter))
;;
;; The procedure is asked again when the document changes, so on every key: it should be quick, and give an equal look while nothing about the pages is another.
;;
;; Larger and smaller text makes the pages larger and smaller with all that is on them, by the text view's #:zoom, so every page ends where it did.
(require racket/contract/base racket/list
         (only-in "../rally/rally/main.rkt" call-after signal signal-peek signal-ref signal-set!)
         (only-in "../rally/rally/draw.rkt" font-size font-with font? text-size)
         (only-in "../rally/rally/editor.rkt" page-setup decoration-provider decoration-source/c make-editor-state sel-range-head selection-main text-view-page-at text-view-page-count text-view-state-of text-view-state-selection)
         (only-in "../rackmac-kernel/part/text.rkt" document-properties document-text document? make-document property-set->list rope->string string->rope)
         "../rackmac-kernel/main.rkt" "entries.rkt" "look.rkt" "menus.rkt" "settings.rkt" "workspace.rkt")
(provide show-pages show-continuous
         (contract-out
          [paper-in (-> document-record? workspace? view-id? (or/c #f paper-look?))]        ; as the person has chosen; #f for one long page
           [paper-of (-> document-record? workspace? view-id? (or/c #f paper-look?))]        ; whatever the person has chosen: what it is printed on
           [paragraph-space-in (-> document-record? workspace? view-id? (or/c 'both 'larger))]   ; what is left between two paragraphs, on pages or not
           ;; Its page-setup, with letters in this font. For the screen a pixel of the paper is a pixel of the window. #:print? is for paper of the true size.
           ;; count: how many pages there are of all, for one section of several. looks: what gives the decorations of a header or footer.
           [setup-of (->* (paper-look? font?) (#:print? boolean? #:count (or/c #f exact-positive-integer?) #:looks (or/c #f procedure?)) any/c)]
           [edge-looks-for (-> document-record? workspace? view-id? (or/c #f procedure?))]    ; those that its kind has; the same one each time
           [paper-text-size (-> font? (>/c 0))]                                              ; the size of a text view's letters on it, as a multiple of that font's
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
(define (paragraph-space-in record w view)
  (define its (offered-paper (scope-chain w (current-registry) view) record))
  (if its (paper-look-paragraph-space its) 'both))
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
(define (paper-text-size letters) (/ usual-size (font-size letters)))
(define room-round 6)      ; above and below a header, at least

(define (setup-of p letters #:print? [print? #f] #:count [count #f] #:looks [looks #f])
  (define per-point (if print? 4/3 1))        ; pixels of the text to a point: it is laid out at 96 to the inch, and a point is a 72nd
  (define (scaled n) (/ n per-point))
  (define its-letters (font-with letters #:size usual-size))
  (define-values (top right bottom left) (apply values (paper-look-margins p)))
  (define row (let-values ([(_w h) (text-size "Xg" its-letters)]) (* h (paper-look-line-spacing p))))
  ;; One that its margin has no room for pushes the text away. All pages have the same margins (rally #629), so the highest counts for all.
  (define (room-for side margin)
    (for/fold ([margin margin]) ([e (in-list (paper-look-edges p))] #:when (and (eq? (page-edge-side e) side) (page-edge-height e)))
      (define needs (if (page-edge-distance e) (+ (page-edge-distance e) (page-edge-height e)) (+ (page-edge-height e) (* 2 room-round))))
      (max margin (min (/ (paper-look-height p) 3) needs))))
  (define-values (above below) (values (room-for 'header top) (room-for 'footer bottom)))
  (page-setup #:scale per-point
              #:paper (cons (scaled (paper-look-width p)) (scaled (paper-look-height p)))
              #:margins (map scaled (list above right below left))
              #:header (edge-of p 'header count above row looks) #:footer (edge-of p 'footer count below row looks)))

;; What stands in a margin of page n of so many. The text view lays each out once for as long as it is given the same one, so they are kept, and pages that say the same have the same one.
(define most-kept 100)
(define (edge-of p side whole-count room row looks)
  (define kept (make-hash))
  (define (on-page n)
    (define number (+ n (paper-look-first-number p) -1))
    (define on (cond [(and (= n 1) (paper-look-first-page? p)) 'first] [(and (even? number) (paper-look-even-pages? p)) 'even] [else 'default]))
    (values number (findf (lambda (e) (and (eq? (page-edge-side e) side) (eq? (page-edge-on e) on))) (paper-look-edges p))))
  (and (ormap (lambda (e) (eq? (page-edge-side e) side)) (paper-look-edges p))
       (lambda (n its-count)
         (define-values (number its) (on-page n))
         (define count (or whole-count its-count))
         (define (said which) (number->string (if (eq? which 'page) number count)))
         (when (>= (hash-count kept) most-kept) (hash-clear! kept))
         (and its
              (hash-ref! kept (list (page-edge-on its) (for/list ([n (in-list (page-edge-numbers its))]) (said (third n))))
                         (lambda () (edge-state (placed-edge (with-numbers its said) side room row its) looks)))))))

;; An editor state, which Rally shows as its own decorations have it.
(define (edge-state document looks)
  (define sources (if looks (with-handlers ([exn:fail? (lambda (_e) '())]) (looks document)) '()))
  (make-editor-state (document-text document) #:properties (document-properties document)
                     #:extensions (for/list ([s (in-list sources)]) (decoration-provider 'edge (lambda (_state) s)))))

;; The document of an edge with the numbers of a page in it, each with the properties of the words that stood there.
(define (with-numbers e said)
  (define d (page-edge-text e))
  (define numbers (sort (page-edge-numbers e) < #:key first))
  (cond
    [(null? numbers) d]
    [else
     (define words (rope->string (document-text d)))
     (define-values (pieces moves _at)        ; moves: (list from to how much longer) each
       (for/fold ([pieces '()] [moves '()] [at 0] #:result (values (reverse (cons (substring words at) pieces)) (reverse moves) at)) ([n (in-list numbers)])
         (define its (said (third n)))
         (values (list* its (substring words at (first n)) pieces) (cons (list (first n) (second n) (- (string-length its) (- (second n) (first n)))) moves) (second n))))
     (define (moved place)
       (for/fold ([to place]) ([m (in-list moves)])
         (cond [(>= place (second m)) (+ to (third m))] [(> place (first m)) (- to (- place (first m)))] [else to])))
     (define settings
       (for*/list ([s (in-list (property-set->list (document-properties d)))] [from (in-value (moved (first s)))] [to (in-value (moved (second s)))] #:when (< from to)) (list* from to (cddr s))))
     (make-document (string->rope (apply string-append pieces)) settings)]))

;; Rally sets a header in the middle of its margin. One that says how far it is from the edge of the paper gets a paragraph above it with the space that puts it there, and one
;; below that fills the margin. row: how high an empty paragraph is.
(define (placed-edge d side room row its)
  (define distance (page-edge-distance its))
  (cond
    [(not distance) d]
    [else
     (define words (rope->string (document-text d)))
     (define above (max 0 (- (if (eq? side 'header) distance (- room distance (or (page-edge-height its) row))) row)))
     (define end (+ 1 (string-length words)))
     (make-document (string->rope (string-append "\n" words "\n"))
                    (append (list (list 0 1 'space-after above) (list end (add1 end) 'space-before room))
                            (for/list ([s (in-list (property-set->list (document-properties d)))]) (list* (add1 (first s)) (add1 (second s)) (cddr s)))))]))

;; ---- for print (printing.rkt) ----------------------------------------------------------------------------

(define-registry-kind paper-sections
  #:key symbol? #:value (-> document-record? (listof paper-section?)) #:combine 'all #:access '(documents read)
  #:doc "The parts of a document that are printed on paper of their own, in order.")
(define-registry-kind paper-notes
  #:key symbol? #:value (-> document-record? (listof (cons/c string? string?))) #:combine 'all #:access '(documents read)
  #:doc "The footnotes and endnotes of a document, which are printed after its text: the mark and the words of each.")
(define-registry-kind edge-decorations
  #:key symbol? #:value (-> document? (listof decoration-source/c)) #:combine 'all #:access '(documents read)
  #:doc "How a header or a footer looks: a procedure of its document, as page-edge has it, that gives a list of decorations.")
(define (edge-looks-for _record w view)
  (define all (resolve-every 'edge-decorations (scope-chain w (current-registry) view)))
  (and (pair? all) (entry-value (first all))))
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
