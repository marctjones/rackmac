#lang racket/base
;; A text on pages of paper: what a kind of document says of them, as a paper-look (entries.rkt), becomes the page-setup that the text view takes, with the person's
;; own choice between pages and one long page; and the status line says which page the caret is on.
;;
;;   (register! 'text-pages 'letter (lambda (record) (paper-look 794 1123 '(96 96 96 96) 1 1 #f #f '() 'both (hash))) #:scope (in-kind 'letter))
;;
;; The procedure is asked again when the document changes, so on every key: it should be quick, and give an equal look while nothing about the pages is another.
;;
;; Larger and smaller text makes the pages larger and smaller with all that is on them, by the text view's #:zoom, so every page ends where it did.
(require racket/contract/base racket/list
         (only-in "../rally/rally/main.rkt" call-after signal signal-peek signal-ref signal-set!)
         (only-in "../rally/rally/draw.rkt" fill-rect! font-size font-with font? render-picture)
         (only-in "../rally/rally/editor.rkt" page-info-section-page page-setup decoration-provider decoration-set decoration-source/c inline-image replace-range make-editor-state sel-range-head selection-main text-view-page-at text-view-page-count text-view-state-of text-view-state-selection)
         (only-in "../rackmac-kernel/part/text.rkt" document-properties document-text document? make-document property-set->list rope->string rope-length rope-ref-string string->rope)
         "../rackmac-kernel/main.rkt" "entries.rkt" "look.rkt" "menus.rkt" "settings.rkt" "workspace.rkt")
(provide show-pages show-continuous
         (contract-out
          [paper-in (-> document-record? workspace? view-id? (or/c #f paper-look?))]        ; as the person has chosen; #f for one long page
           [paper-of (-> document-record? workspace? view-id? (or/c #f paper-look?))]        ; whatever the person has chosen: what it is printed on
           [paragraph-space-in (-> document-record? workspace? view-id? (or/c 'both 'larger))]   ; what is left between two paragraphs, on pages or not
           ;; Its page-setup, with letters in this font. For the screen a pixel of the paper is a pixel of the window. #:print? is for paper of the true size.
           ;; editable: what gives a text that can be edited in the page (margin-texts in margins.rkt), or #f for a page that only shows.
           ;; count: how many pages there are of all, for one section of several. looks: what gives the decorations of a header or footer.
           [setup-of (->* (paper-look? font?) (#:print? boolean? #:count (or/c #f exact-positive-integer?) #:looks (or/c #f procedure?) #:feet hash? #:editable (or/c #f procedure?)) any/c)]
           [feet-for (-> document-record? workspace? view-id? hash?)]                         ; what stands at the foot of its pages, by name
           ;; That for a page-setup, with what separates it from the text; #f and #f for none.
           [foot-of (->* (hash? (or/c #f procedure?)) ((or/c #f procedure?)) (values (or/c #f procedure?) (or/c #f procedure?)))]
           [edge-looks-for (-> document-record? workspace? view-id? (or/c #f procedure?))]    ; those that its kind has; the same one each time
           [paper-text-size (-> font? (>/c 0))]                                              ; the size of a text view's letters on it, as a multiple of that font's
           [sections-for (-> document-record? workspace? view-id? (listof paper-section?))]     ; the parts that are printed on paper of their own; '() for one that has none
           [notes-for (-> document-record? workspace? view-id? list?)]                          ; the mark and the words of each note that is printed after the text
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
  (and its (room-on? its)
       (if (for/and ([own (in-hash-values (paper-look-sections its))]) (room-on? own))
           its
           (struct-copy paper-look its [sections (for/hasheqv ([(number own) (in-hash (paper-look-sections its))] #:when (room-on? own)) (values number own))]))))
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

(define (setup-of p letters #:print? [print? #f] #:count [count #f] #:looks [looks #f] #:feet [feet nothing-at-foot] #:editable [editable #f])
  (define-values (foot separator) (foot-of feet looks editable))
  (define per-point (if print? 4/3 1))        ; pixels of the text to a point: it is laid out at 96 to the inch, and a point is a 72nd
  (define (scaled n) (/ n per-point))
  (define (setup p sections foot separator)      ; the pages of a section have no foot of their own
    (define (distance side) (for/or ([e (in-list (paper-look-edges p))]) (and (eq? (page-edge-side e) side) (page-edge-distance e) (scaled (page-edge-distance e)))))
    (page-setup #:scale per-point
                #:paper (cons (scaled (paper-look-width p)) (scaled (paper-look-height p)))
                #:margins (map scaled (paper-look-margins p))
                #:header (edge-of p 'header count looks editable) #:footer (edge-of p 'footer count looks editable)
                #:header-distance (distance 'header) #:footer-distance (distance 'footer)
                #:first-number (paper-look-first-number p)
                #:foot foot #:foot-separator separator
                #:sections sections))
  (setup p (for/hash ([(number its) (in-hash (paper-look-sections p))]) (values number (setup its (hash) #f #f))) foot separator))

;; What stands in a margin of the page with this number, of so many. The text view lays each out once for as long as it is given the same one, so they are kept, and pages that say the
;; same have the same one.
(define most-kept 100)
(define (edge-of p side whole-count looks editable)
  (define kept (make-hash))
  (define (on-page number first?)
    (define on (cond [(and first? (paper-look-first-page? p)) 'first] [(and (even? number) (paper-look-even-pages? p)) 'even] [else 'default]))
    (findf (lambda (e) (and (eq? (page-edge-side e) side) (eq? (page-edge-on e) on))) (paper-look-edges p)))
  (and (ormap (lambda (e) (eq? (page-edge-side e) side)) (paper-look-edges p))
       (lambda (number its-count info)
         (define its (on-page number (= (page-info-section-page info) 1)))
         (define count (or whole-count its-count))
         (define (said which) (number->string (if (eq? which 'page) number count)))
         (when (>= (hash-count kept) most-kept) (hash-clear! kept))
         (and its
              (hash-ref! kept (list (page-edge-on its) (for/list ([n (in-list (page-edge-numbers its))]) (said (third n))))
                         (lambda () (if (and editable (page-edge-name its) (closed? (page-edge-text its))) (editable-edge its said looks editable) (edge-state (with-numbers its said) looks))))))))
;; Its text is the same one on all pages, and the numbers are only shown in their places.
(define (editable-edge e said looks editable)
  (define numbers (for/list ([n (in-list (sort (page-edge-numbers e) < #:key first))]) (replace-range (first n) (second n) (said (third n)))))
  (editable (kept-state (page-edge-text e) looks) (cons 'edge (page-edge-name e)) (if (eq? (page-edge-side e) 'header) "Header" "Footer") (if (null? numbers) '() (list (decoration-set numbers)))))
;; Rally edits a text in a margin only when a line break ends it.
(define (closed? document) (let ([n (rope-length (document-text document))]) (and (positive? n) (string=? (rope-ref-string (document-text document) (sub1 n) n) "\n"))))

;; An editor state, which Rally shows as its own decorations have it.
(define (edge-state document looks)
  (define sources (if looks (with-handlers ([exn:fail? (lambda (_e) '())]) (looks document)) '()))
  (make-editor-state (document-text document) #:properties (document-properties document)
                     #:extensions (for/list ([s (in-list sources)]) (decoration-provider 'edge (lambda (_state) s)))))

;; ---- at the foot -----------------------------------------------------------------------------------------

(define (foot-of feet looks [editable #f])
  (if (hash-empty? feet)
      (values #f #f)
      (values (lambda (name)
                (define d (hash-ref feet name #f))
                (define state (and d (kept-state d looks)))
                (if (and state editable (closed? d)) (editable state (cons 'foot name) "Note" '()) state))
              (lambda (_goes-on?) line-above))))
;; The same one for as long as the document is, also in another page-setup, so that a note that is as it was is laid out once.
(define kept-states (make-ephemeron-hasheq))      ; document -> (cons looks state)
(define (kept-state document looks)
  (define before (hash-ref kept-states document #f))
  (cond [(and before (eq? (car before) looks)) (cdr before)]
        [else (define made (edge-state document looks))
              (hash-set! kept-states document (cons looks made))
              made]))
;; A short line, as word processors have it: two inches.
(define line-above
  (let ([line (inline-image (render-picture 384 14 (lambda (g) (fill-rect! g "#808080" 0 6 384 2))) #:width 192 #:description "")])
    (make-editor-state "\uFFFC\n" #:extensions (list (decoration-provider 'line-above (let ([shown (decoration-set (list (replace-range 0 1 line)))]) (lambda (_state) shown)))))))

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

;; ---- for print (printing.rkt) ----------------------------------------------------------------------------

(define-registry-kind paper-sections
  #:key symbol? #:value (-> document-record? (listof paper-section?)) #:combine 'all #:access '(documents read)
  #:doc "The parts of a document that are printed on paper of their own, in order.")
(define-registry-kind paper-notes
  #:key symbol? #:value (-> document-record? (listof (cons/c string? string?))) #:combine 'all #:access '(documents read)
  #:doc "The notes of a document that are printed after its text, such as endnotes: the mark and the words of each.")
(define-registry-kind page-feet
  #:key symbol? #:value (-> document-record? (hash/c any/c document? #:immutable #t)) #:combine 'all #:access '(documents read)
  #:doc "What stands at the foot of the page with a place in the text, such as a footnote: a document for each value that the property foot has on a letter there.")
(define-registry-kind edge-decorations
  #:key symbol? #:value (-> document? (listof decoration-source/c)) #:combine 'all #:access '(documents read)
  #:doc "How a header, a footer or what is at the foot of a page looks: a procedure of its document that gives a list of decorations.")
(define (edge-looks-for _record w view)
  (define all (resolve-every 'edge-decorations (scope-chain w (current-registry) view)))
  (and (pair? all) (entry-value (first all))))
(define ((asked kind) record w view)
  (define e (let ([all (resolve-every kind (scope-chain w (current-registry) view))]) (and (pair? all) (first all))))
  (if e (with-handlers ([exn:fail? (lambda (_e) '())]) ((entry-value e) record)) '()))
(define sections-for (asked 'paper-sections))
(define notes-for (asked 'paper-notes))
(define nothing-at-foot (hash))
(define (feet-for record w view) (let ([its ((asked 'page-feet) record w view)]) (if (hash? its) its nothing-at-foot)))

;; ---- which page it is ---------------------------------------------------------------------------------

;; The page is asked for a moment after the caret moved, so that a key does not wait for it.
(define places (signal (hasheqv) #:equal? equal?))       ; a view -> what is said of it
(define pause 80)
(define waiting (make-hasheqv))                          ; a view -> what stops the question that waits; the window's thread alone uses it
(define (note-page! view element p)
  ((hash-ref waiting view (lambda () void)))
  (cond
    [p (hash-set! waiting view (call-after pause (lambda () (hash-remove! waiting view) (say! view (words-for element)))))]
    [else (hash-remove! waiting view) (say! view #f)]))
(define (say! view words)
  (define w (signal-peek workspace-signal))
  (define others (for/hasheqv ([(v said) (in-hash (signal-peek places))] #:when (and (view-of w v) (not (eqv? v view)))) (values v said)))
  (void (signal-set! places (if words (hash-set others view words) others))))
(define (words-for element)
  (define count (text-view-page-count element))
  (define page (text-view-page-at element (sel-range-head (selection-main (text-view-state-selection (text-view-state-of element))))))
  (and page (string-append "Page " (number->string page) (if count (format " of ~a" count) ""))))
(define (page-words view) (hash-ref (signal-ref places) view #f))
