#lang racket/base
;; The slides of a note that is a deck (docs/SLIDES.md, "Slides from Markdown"), for the slides part, by rackmac/slides. The note is made into a PowerPoint file
;; (rackmac-mdslides/pptx.rkt), and that is read as any other: so the slides beside the note, the show, the PDF and the exported file look the same. note-decks.rkt has what is
;; asked of every note, and loads this when the first one is a deck.
(require racket/contract/base racket/list
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/text.rkt" document-text rope->string)
         (only-in "../rackmac-flow/main.rkt" cell cell-attrs flow-doc flow-doc? flow-doc-blocks flow-loss flow-loss-node node-attrs para para? row row-cells table table-rows) "../rackmac-slides/main.rkt" "../rackmac-mdslides/main.rkt" "../rackmac-mdslides/pptx.rkt" (only-in "../rackmac-pptx/main.rkt" movable-place open-presentation read-presentation)
         "elsewhere.rkt" (only-in "../rackmac-notes/word.rkt" word-picture-bytes word-picture-height word-picture-width) "note-picture.rkt" "slide-reading.rkt" "slides-read.rkt")
(provide
 (contract-out
  ;; Both for note-decks.rkt, which has asked whether the note may be a deck; #f for one that is none after all. Where they are called is the kernel's.
  ;; Each slide's attrs say 'from, where its text starts in the note, 'text, all of the note that they were made of, and 'choosable, the places on it that can be chosen, in the order
  ;; of the note. What is on it says 'source, what of the note it is made of (rackmac-mdslides/pptx.rkt), and so does each cell of a table: (list 'cell id).
  [deck-slides-read (-> document-record? (or/c #f string? slides-read?))]
  [deck-slides-file (-> document-record? (or/c #f string? (cons/c bytes? (listof string?))))]
  ;; Which slide the place in the note belongs to.
  [slide-at-place (-> slides-read? exact-nonnegative-integer? exact-nonnegative-integer?)]
  ;; How many steps a slide has in a show, and the slide as it is after so many of them.
  [slide-step-count (-> slide? exact-nonnegative-integer?)]
  [slide-up-to (-> slide? exact-nonnegative-integer? slide?)]))

;; ---- its pictures -----------------------------------------------------------------------------------

;; Kept while nothing in the file changed: path -> (cons stamp picture). The threads that read them only ever put another hash in its place.
(define kept (hash))
(define most-kept (* 128 1024 1024))
(define (stamp path) (with-handlers ([exn:fail:filesystem? (lambda (_) #f)]) (cons (file-size path) (file-or-directory-modify-seconds path))))
(define (known path) (let ([k (hash-ref kept path #f)]) (and k (equal? (car k) (stamp path)) k)))
(define (keep! path its)
  (define size (for/sum ([k (in-hash-values kept)]) (if (cdr k) (bytes-length (word-picture-bytes (cdr k))) 0)))
  (set! kept (hash-set (if (> size most-kept) (hash) kept) path (cons (stamp path) its))))
;; ref -> picture, of all that the deck asks for. A picture is decoded or drawn by Rally only where it has to be turned or is an SVG drawing, one at a time.
(define (pictures-of refs source)
  (define files (for*/hash ([ref (in-list refs)] [file (in-value (note-picture-file ref source))] #:when file) (values ref file)))
  (unless (for/and ([file (in-hash-values files)]) (known file))
    (elsewhere 'read-pictures #:parallel? #f
      (lambda () (for ([(ref file) (in-hash files)] #:unless (known file)) (keep! file (note-picture ref source))))))
  (for*/hash ([(ref file) (in-hash files)] [k (in-value (known file))] #:when (and k (cdr k))) (values ref (cdr k))))

(define (deck-of record) (read-md-deck (rope->string (document-text (document-record-value record)))))

;; ---- its slides -------------------------------------------------------------------------------------

(define (source-of record) (let ([s (document-record-source record)]) (and (path? s) s)))
;; use: is given the deck, its view and its pictures, on another processor.
(define (with-deck record use)
  (define read (elsewhere 'read-deck (lambda () (let ([deck (deck-of record)]) (and deck (cons deck (slides-lens-get md-slides-lens deck)))))))
  (cond
    [(pair? read)
     (define pictures (pictures-of (deck-picture-refs (slides-view-deck (cdr read))) (source-of record)))
     (elsewhere 'lay-out-deck (lambda () (use (car read) (cdr read) pictures)))]
    [else read]))

;; While a person types, a file with all pictures in it would be packed and unpacked for nothing. So for the window each is a few bytes with its address, and what was read has the pictures again.
(define mark #"\211PNG\r\n\32\n for ")
(define (deck-slides-read record)
  (with-deck record
    (lambda (its-deck view pictures)
      (define (stand-in ref)
        (define p (hash-ref pictures ref #f))
        (and p (list (bytes-append mark (string->bytes/utf-8 ref)) (word-picture-width p) (word-picture-height p))))
      (define made (deck->pptx view #:picture stand-in))
      (define read (read-presentation (open-presentation (made-pptx-bytes made))))
      (define d (slides-view-deck read))
      (define slides
        (for/list ([s (in-list (deck-slides d))] [steps (in-list (made-pptx-steps made))] [sources (in-list (made-pptx-sources made))] [from (in-list (starts-of its-deck view))])
          (define choosable (map (lambda (its) (list (car its))) (sort (filter (lambda (its) (exact-integer? (number-of (cdr its)))) sources) < #:key (lambda (its) (number-of (cdr its))))))
          (define (picture? m) (let ([its (assv (first (movable-place m)) sources)]) (and its (eq? (second its) 'picture))))
          (struct-copy slide s
                       [frames (for/list ([f (in-list (slide-frames s))]) (frame-with-source (frame-with-steps f steps) sources))]
                       [attrs (hash-set* (slide-attrs s) 'from from 'text (md-deck-text its-deck) 'choosable (if (null? choosable) (map (lambda (its) (list (car its))) sources) choosable) 'movables (filter picture? (hash-ref (slide-attrs s) 'movables '())))])))
      (define its-pictures
        (for/hash ([(name bytes) (in-hash (hash-ref (deck-meta d) 'pictures (hash)))])
          (define p (and (> (bytes-length bytes) (bytes-length mark)) (hash-ref pictures (bytes->string/utf-8 (subbytes bytes (bytes-length mark)) #\?) #f)))
          (values name (if p (word-picture-bytes p) bytes))))
      (define losses
        (append (for/list ([l (in-list (slides-view-losses view))] #:unless (flow-loss-node l)) (struct-copy flow-loss l [node 1]))
                (for*/list ([(missing i) (in-parallel (in-list (made-pptx-missing made)) (in-naturals))] [words (in-list missing)]) (flow-loss (add1 i) 'missing words))))
      (slides-view->read (slides-view (struct-copy deck d [slides slides] [meta (hash-set (deck-meta d) 'pictures its-pictures)]) losses)))))
(define (deck-slides-file record)
  (with-deck record
    (lambda (_deck view pictures)
      (define its (deck->pptx view #:picture (lambda (ref) (let ([p (hash-ref pictures ref #f)]) (and p (list (word-picture-bytes p) (word-picture-width p) (word-picture-height p)))))))
      (cons (made-pptx-bytes its) (remove-duplicates (append* (made-pptx-missing its)))))))

;; Where the words of each slide start in the note. A title slide that the front matter makes is at its start.
(define (starts-of its-deck view)
  (define text (md-deck-text its-deck))
  (define of-chunks
    (for*/list ([c (in-list (md-deck-chunks its-deck))] [m (in-value (regexp-match-positions #px"\\S" text (md-chunk-start c) (md-chunk-end c)))] #:when m) (caar m)))
  (if (= (length of-chunks) (length (deck-slides (slides-view-deck view)))) of-chunks (cons 0 of-chunks)))
(define (slide-at-place r at)
  (or (for/last ([s (in-vector (slides-read-slides r))] [i (in-naturals)] #:when (<= (hash-ref (slide-attrs s) 'from 0) at)) i) 0))

;; Of a source, the number of its first block.
(define (number-of source) (let first-of ([its (second source)]) (if (pair? its) (first-of (first its)) its)))
;; sources: as made-pptx has them, by the place of a shape on the slide. What has none is not to be typed in.
(define (frame-with-source f sources)
  (define place (hash-ref (frame-attrs f) 'place #f))
  (define its (and place (assv (car place) sources)))
  (define (with-its attrs source typed?) (let ([a (hash-set attrs 'source source)]) (if (and source typed?) a (hash-set* a 'words #f 'hint #f))))
  (cond
    [(not place) f]
    [(and its (eq? (cadr its) 'table))
     (define d (frame-content f))
     (define t (first (flow-doc-blocks d)))
     (define rows
       (for/list ([r (in-list (table-rows t))] [ids (in-sequences (third its) (in-cycle '(())))])
         (struct-copy row r [cells (for/list ([c (in-list (row-cells r))] [id (in-sequences ids (in-cycle '(#f)))]) (struct-copy cell c [attrs (with-its (cell-attrs c) (and id (list 'cell id)) #t)]))])))
     (struct-copy frame f [content (struct-copy flow-doc d [blocks (list (struct-copy table t [rows rows]))])] [attrs (hash-set (frame-attrs f) 'source '(table))])]
    [else (struct-copy frame f [attrs (with-its (frame-attrs f) (and its (cdr its)) (and its (memq (cadr its) '(words code)) #t))])]))

;; ---- step by step -----------------------------------------------------------------------------------

;; steps: as made-pptx has them, by the place of a shape on the slide.
(define (frame-with-steps f steps)
  (define place (hash-ref (frame-attrs f) 'place #f))
  (define its (and place (assv (car place) steps)))
  (cond
    [(not its) f]
    [(list? (cdr its))
     (define d (frame-content f))
     (struct-copy frame f
                  [content (struct-copy flow-doc d
                                        [blocks (for/list ([b (in-list (flow-doc-blocks d))] [step (in-sequences (cdr its) (in-cycle '(0)))])
                                                  (if (and (para? b) (positive? step)) (struct-copy para b [attrs (hash-set (node-attrs b) 'step step)]) b))])])]
    [else (struct-copy frame f [attrs (hash-set (frame-attrs f) 'step (cdr its))])]))
(define (slide-step-count s)
  (for/fold ([most 0]) ([f (in-list (slide-frames s))])
    (define of-words (if (flow-doc? (frame-content f)) (for/fold ([m 0]) ([b (in-list (flow-doc-blocks (frame-content f)))]) (max m (block-step b))) 0))
    (max most of-words (hash-ref (frame-attrs f) 'step 0))))
;; What comes later keeps its room, so that nothing moves when it comes.
(define (slide-up-to s step)
  (struct-copy slide s
               [frames (for/list ([f (in-list (slide-frames s))] #:when (<= (hash-ref (frame-attrs f) 'step 0) step))
                         (define d (frame-content f))
                         (if (and (flow-doc? d) (for/or ([b (in-list (flow-doc-blocks d))]) (> (block-step b) step)))
                             (struct-copy frame f
                                          [content (struct-copy flow-doc d
                                                                [blocks (for/list ([b (in-list (flow-doc-blocks d))])
                                                                          (if (and (para? b) (> (block-step b) step)) (struct-copy para b [attrs (hash-set (node-attrs b) 'unseen? #t)]) b))])])
                             f))]))
