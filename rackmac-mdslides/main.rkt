#lang racket/base
;; Markdown slides (rackmac#741): a Markdown note read as a deck of the slide model, in pandoc's and
;; Marp's conventions, so the same file presents in Rackmac, in Marp and in pandoc's reveal.js. The
;; note stays an ordinary note, and becomes a deck only
;; when its front matter says so: `marp: true`, `slides: true` or a pandoc `slide-level`. A `---`
;; alone never turns a note into a deck.
;;
;; The tree is the note's text and where its slides are. get reads it as a deck; put writes a new
;; slide order, or slides deleted, back into the text as one change (the sorter), and refuses any
;; other edit: change.rkt makes the changes of what is on a slide, in the text too.
;;
;; Both conventions:
;;   a horizontal rule (`---` after a blank line, `***`, `___`) ends a slide;
;;   the first heading of a slide is its title; images, lists, code and tables are its body.
;; pandoc:
;;   a heading at the slide level or above starts a slide (the slide level is `slide-level` in the
;;   front matter, else the highest heading level followed directly by content); a heading above the
;;   slide level makes a section slide; `title`, `subtitle`, `author` and `date` make a title slide;
;;   `::: notes` holds speaker notes; `::: incremental` lists, a list inside a block quote and
;;   `incremental: true` build item by item; `. . .` pauses; `:::: columns` / `::: column` set columns.
;; Marp:
;;   HTML comments are speaker notes, except directives (`<!-- _class: lead -->`, `<!-- paginate:
;;   true -->`: an underscore applies to this slide only, without one to this slide and the ones
;;   after it); `theme`, `paginate`, `size`, `class`, `header`, `footer`, `backgroundColor`, `color`
;;   in the front matter; `headingDivider: 2` starts a slide at each heading of that level or above;
;;   `![bg](x.png)` is the slide's background. What is not supported is kept in
;;   the text and named in the losses.
(require racket/list racket/string racket/match racket/contract/base
         (prefix-in md: (only-in "../rackmac-markdown/main.rkt" parse-document all-extensions gfm-extensions
                                 document-children front-matter? front-matter-fields block-start block-end
                                 heading? heading-level thematic-break? block-quote? list-block?
                                 block-quote-children))
         "../rackmac-markdown/flow.rkt"
         "../rackmac-flow/main.rkt"
         "../rackmac-slides/main.rkt")

(provide
 (struct-out md-deck) (struct-out md-chunk)
 (contract-out
  [read-md-deck (-> string? (or/c #f md-deck?))]
  [write-md-deck (-> md-deck? string?)]
  [markdown-deck-mode (-> string? (or/c #f 'marp 'pandoc))]
  [md-deck-reorder-refusal (-> md-deck? (or/c #f string?))]
  [md-slides-lens slides-lens?]
  ;; For places.rkt. The pieces of the note that are slides. Of one of them, what words and pictures are on it: each (list id block kind place), where block is of
  ;; rackmac-markdown's tree of a text of its own, kind is that of its region ('main, 'notes or a column), and place gives where a letter of that text is in the note.
  ;; id: what the slide's blocks have as 'source.
  [md-deck-slide-chunks (-> md-deck? (listof md-chunk?))]
  [md-chunk-blocks (-> md-deck? md-chunk? (listof (list/c exact-nonnegative-integer? any/c any/c (-> exact-nonnegative-integer? exact-nonnegative-integer?))))]
  [md-deck-slide-level (-> md-deck? (or/c #f exact-nonnegative-integer?))]
  ;; What a comment says of how a slide looks, as (list key value ...), or #f for one that is a note or nothing.
  [comment-directives (-> string? (or/c #f (listof (cons/c string? string?))))]))

;; text: the whole note. mode: 'marp or 'pandoc. fields: the front matter, an alist. head: the length
;; of the text before the first chunk (the front matter). chunks: the note cut at slide boundaries.
(struct md-deck (text mode fields head chunks) #:transparent)
;; start, end: the chunk's text in the note. sep: the separator after it (a rule's line, or "").
(struct md-chunk (start end sep) #:transparent)

;; ---- which notes are decks --------------------------------------------------------------------------

(define (field fields key) (let ([e (assoc key fields)]) (and e (cdr e))))
(define (truthy? v) (and v (member (if (string? v) (string-downcase v) v) '("true" "yes" "on" #t)) #t))

(define (front-matter-of text)
  (define d (md:parse-document text #:extensions md:all-extensions))
  (define fm (findf md:front-matter? (md:document-children d)))
  (values d fm (or (and fm (md:front-matter-fields fm)) '())))

(define (mode-of fields)
  (cond [(truthy? (field fields "marp")) 'marp]
        [(or (truthy? (field fields "slides")) (field fields "slide-level")) 'pandoc]
        [else #f]))

(define (markdown-deck-mode text)
  (define-values (_ __ fields) (front-matter-of text))
  (mode-of fields))

;; ---- cutting the note into chunks ---------------------------------------------------------------

;; The end of the line holding position i, past its line break.
(define (line-end text i)
  (let loop ([i i])
    (cond [(>= i (string-length text)) (string-length text)]
          [(char=? (string-ref text i) #\newline) (add1 i)]
          [else (loop (add1 i))])))

;; pandoc's slide level: the highest (smallest) heading level followed directly by something that is
;; not a heading.
(define (default-slide-level blocks)
  (define levels
    (for/list ([b (in-list blocks)] [next (in-sequences (if (pair? blocks) (cdr blocks) '()) (in-value #f))]
               #:when (and (md:heading? b) next (not (md:heading? next)) (not (md:thematic-break? next))))
      (md:heading-level b)))
  (if (null? levels) 1 (apply min levels)))

(define (slide-level-of mode fields blocks)
  (define (said key) (let ([v (field fields key)]) (and (string? v) (string->number v))))
  (case mode
    [(pandoc) (or (said "slide-level") (default-slide-level blocks))]
    [(marp) (said "headingDivider")]
    [else #f]))

(define (read-md-deck text)
  (define-values (doc fm fields) (front-matter-of text))
  (define mode (mode-of fields))
  (and mode
       (let* ([blocks (filter (lambda (b) (not (md:front-matter? b))) (md:document-children doc))]
              [level (slide-level-of mode fields blocks)]
              [head (if fm (line-end text (md:block-end fm)) 0)])
         ;; Cut points: (start-of-next-chunk . separator-text-or-"") at each rule and slide heading.
         (define cuts
           (for*/list ([b (in-list blocks)]
                       #:when (or (md:thematic-break? b)
                                  (and level (md:heading? b) (<= (md:heading-level b) level))))
             (if (md:thematic-break? b)
                 (list (md:block-start b) (line-end text (md:block-end b)) #t)
                 (list (md:block-start b) (md:block-start b) #f))))
         (define chunks
           (let loop ([start head] [cuts cuts] [acc '()])
             (match cuts
               ['() (reverse (cons (md-chunk start (string-length text) "") acc))]
               [(cons (list cut-start next-start rule?) rest)
                (if (and (not rule?) (= cut-start start))
                    (loop start rest acc)          ; a heading that already starts this chunk
                    (loop next-start rest (cons (md-chunk start cut-start (substring text cut-start next-start)) acc)))])))
         (md-deck text mode fields head chunks))))

(define (write-md-deck t) (md-deck-text t))

(define (chunk-text t c) (substring (md-deck-text t) (md-chunk-start c) (md-chunk-end c)))
(define (blank? s) (regexp-match? #px"^\\s*$" s))

;; The chunks that are slides: the ones with something in them.
(define (slide-chunks t) (filter (lambda (c) (not (blank? (chunk-text t c)))) (md-deck-chunks t)))

(define (md-deck-slide-chunks t) (slide-chunks t))
(define (md-chunk-blocks t c)
  (define found '())
  (chunk->slide t c 1 #f '() #:seen (lambda (id its r) (set! found (cons (list id its (region-kind r) (lambda (at) (place-in (region-from r) at))) found))))
  (reverse found))
(define (md-deck-slide-level t) (slide-level-of (md-deck-mode t) (md-deck-fields t) (note-blocks t)))
(define (note-blocks t) (filter (lambda (b) (not (md:front-matter? b))) (md:document-children (md:parse-document (md-deck-text t) #:extensions md:all-extensions))))

;; ---- one chunk into regions ---------------------------------------------------------------------

;; A chunk's lines sorted into regions: main text, notes, columns, with pauses and incremental marks,
;; and comments taken out as notes or directives. from: where its letters are in the note (stretches).
(struct region (kind text step incremental? from) #:transparent)   ; kind: 'main 'notes or (column n)

;; Text that was put together from pieces of another says where they came from: a list of (at . place) in
;; order, the letters from `at` on being those from `place` on, up to the next.
(define (place-in stretches at)
  (define s (for/last ([s (in-list stretches)] #:when (<= (car s) at)) s))
  (if s (+ (cdr s) (- at (car s))) at))
;; The stretches of the letters from..to of such a text, as those of a text in which they begin at `at`.
(define (stretches-within stretches from to at)
  (cons (cons at (place-in stretches from))
        (for/list ([s (in-list stretches)] #:when (< from (car s) to)) (cons (+ at (- (car s) from)) (cdr s)))))

(define marp-directives
  '("theme" "paginate" "header" "footer" "class" "backgroundColor" "backgroundImage" "color" "size"
    "headingDivider" "style" "math" "lang" "title" "description" "author" "url" "image"))
(define supported-directives '("paginate" "header" "footer" "class" "backgroundColor" "color" "theme" "size"))

;; Comments out of the text: (values text stretches notes directives), directives an alist (key . value),
;; a key with "_" first for this slide only. A comment of directives alone is Marp's; any other is a note.
(define comment #px"<!--(.*?)-->[ \t]*\n?")
(define (comment-directives body)
  (define lines (filter (lambda (l) (not (blank? l))) (string-split body "\n")))
  (define kvs (for/list ([l (in-list lines)])
                (define m (regexp-match #px"^\\s*(_?)([A-Za-z]+)\\s*:\\s*(.*?)\\s*$" l))
                (and m (member (caddr m) marp-directives)
                     (cons (string-append (cadr m) (caddr m)) (cadddr m)))))
  (and (pair? kvs) (andmap values kvs) kvs))
(define (take-comments s)
  (define-values (pieces stretches notes dirs at from)
    (for/fold ([pieces '()] [stretches '()] [notes '()] [dirs '()] [at 0] [from 0])
              ([m (in-list (regexp-match-positions* comment s #:match-select values))])
      (define body (substring s (car (cadr m)) (cdr (cadr m))))
      (define its (comment-directives body))
      (values (cons (substring s from (caar m)) pieces) (cons (cons at from) stretches)
              (if its notes (cons (string-trim body) notes)) (if its (append dirs its) dirs)
              (+ at (- (caar m) from)) (cdar m))))
  (values (string-append* (reverse (cons (substring s from) pieces))) (reverse (cons (cons at from) stretches))
          (reverse notes) dirs))

;; pandoc's fenced divs, pauses and columns, line by line, outside code fences.
(define (regions-of s stretches mode deck-incremental?)
  ;; each line with where it is in s
  (define lines
    (let ([at 0]) (for/list ([l (in-list (regexp-split #rx"\n" s))]) (begin0 (cons at l) (set! at (+ at (string-length l) 1))))))
  (define regions '())
  (define (emit! kind its step inc?)
    (define-values (from _)
      (for/fold ([from '()] [at 0]) ([l (in-list its)])
        (define long (string-length (cdr l)))
        (values (append from (stretches-within stretches (car l) (+ (car l) long 1) at)) (+ at long 1))))
    (set! regions (cons (region kind (string-join (map cdr its) "\n") step inc? from) regions)))
  (let loop ([ls lines] [stack '()] [buf '()] [step 0] [fence #f] [column 0])
    (define (kind-of stack)
      (cond [(member 'notes stack) 'notes]
            [(member 'column stack) (list 'column column)]
            [else 'main]))
    (define (inc? stack)
      (cond [(member 'nonincremental stack) #f]
            [(member 'incremental stack) #t]
            [else deck-incremental?]))
    (define (flush) (unless (null? buf)
                      (emit! (kind-of stack) (reverse buf) step (inc? stack))))
    (cond
      [(null? ls) (flush)]
      [else
       (define l (cdar ls))
       (define fence-m (regexp-match #px"^\\s{0,3}(```+|~~~+)" l))
       (cond
         [fence (loop (cdr ls) stack (cons (car ls) buf) step
                      (if (and fence-m (string-prefix? (cadr fence-m) fence)) #f fence) column)]
         [fence-m (loop (cdr ls) stack (cons (car ls) buf) step (cadr fence-m) column)]
         [(and (eq? mode 'pandoc) (regexp-match #px"^\\s*:{3,}\\s*\\{?\\.?([A-Za-z-]*)\\}?\\s*$" l))
          => (lambda (m)
               (flush)
               (define name (cadr m))
               (cond
                 [(string=? name "") (loop (cdr ls) (if (null? stack) '() (cdr stack)) '() step #f column)]
                 [else
                  (define tag (string->symbol name))
                  (loop (cdr ls) (cons (if (memq tag '(notes incremental nonincremental columns column)) tag 'div) stack)
                        '() step #f (if (eq? tag 'column) (add1 column) column))]))]
         [(and (eq? mode 'pandoc) (regexp-match? #px"^\\s*\\.\\s\\.\\s\\.\\s*$" l))
          (flush)
          (loop (cdr ls) stack '() (add1 step) #f column)]
         [else (loop (cdr ls) stack (cons (car ls) buf) step #f column)])]))
  (reverse regions))

;; ---- regions into frames ------------------------------------------------------------------------

;; Blocks of a region's text as flow blocks, with build steps: from `base`, and one more for each item
;; of an incremental list. Returns (values blocks losses last-step). A block quote that holds only a
;; list is pandoc's incremental list. seen: is told the id of each block with words, and what it was made of.
(define (region->blocks r base next! seen)
  (define text (region-text r))
  (define md (md:document-children (md:parse-document text #:extensions md:gfm-extensions)))
  (define step base)
  (define-values (blocks losses)
    (for/fold ([bs '()] [ls '()] #:result (values (reverse bs) ls)) ([b (in-list md)])
      (define quoted-list? (and (md:block-quote? b) (= (length (md:block-quote-children b)) 1)
                                (md:list-block? (car (md:block-quote-children b)))))
      (define incremental? (and (or quoted-list? (region-incremental? r)) (or quoted-list? (md:list-block? b))))
      (define-values (fbs fls) (markdown-blocks->flow (if quoted-list? (md:block-quote-children b) (list b)) text next! #:seen (lambda (id its) (seen id its r))))
      (define stepped
        (for/list ([fb (in-list fbs)])
          (cond [(and incremental? (item? fb) (= (item-level fb) 0)) (set! step (add1 step)) (with-step fb step)]
                [else (with-step fb step)])))
      (values (append (reverse stepped) bs) (append ls fls))))
  (values blocks losses step))

(define (with-step b step) (if (zero? step) b (with-attr b 'step step)))
(define (with-attr b key value)
      (let ([a (hash-set (node-attrs b) key value)])
        (match b
          [(? para?) (struct-copy para b [attrs a])] [(? item?) (struct-copy item b [attrs a])]
          [(? code?) (struct-copy code b [attrs a])] [(? blockquote?) (struct-copy blockquote b [attrs a])]
          [(? table?) (struct-copy table b [attrs a])] [(? image?) (struct-copy image b [attrs a])]
          [(? island?) (struct-copy island b [attrs a])] [(? page-break?) (struct-copy page-break b [attrs a])]
          [(? row?) (struct-copy row b [attrs a])] [(? cell?) (struct-copy cell b [attrs a])])))

(define (with-id b id)
  (match b
    [(? para?) (struct-copy para b [id id])] [(? item?) (struct-copy item b [id id])]
    [(? code?) (struct-copy code b [id id])] [_ b]))

(define (counter) (let ([n 0]) (lambda () (begin0 n (set! n (add1 n))))))

;; A frame's document from blocks numbered by one counter: renumbered from 0, so a frame stands alone.
(define (frame-doc blocks)
  (define next! (counter))
  (define (renumber was)
    (define id (next!))
    ;; its place among all that is on the slide, by which places.rkt finds its words in the note
    (define n (with-attr was 'source (node-id was)))
    (match n
      [(? para?) (struct-copy para n [id id])] [(? item?) (struct-copy item n [id id])]
      [(? code?) (struct-copy code n [id id])]
      [(? blockquote?) (struct-copy blockquote n [id id] [children (map renumber (blockquote-children n))])]
      [(? table?) (struct-copy table n [id id] [rows (map renumber (table-rows n))])]
      [(? row?) (struct-copy row n [id id] [cells (map renumber (row-cells n))])]
      [(? cell?) (struct-copy cell n [id id] [children (map renumber (cell-children n))])]
      [(? image?) (struct-copy image n [id id])] [(? island?) (struct-copy island n [id id])]
      [(? page-break?) (struct-copy page-break n [id id])]))
  (make-flow-doc (map renumber blocks)))

;; What the front matter says, a line for each of these fields.
(define (frame-doc-of keys lines)
  (make-flow-doc (for/list ([key (in-list keys)] [l (in-list lines)] [i (in-naturals)]) (para i (hasheq 'source key) 'body (list (run l no-marks))))))

;; A paragraph that is only a Marp background image, else #f.
(define (background-of b)
  (and (image? b) (regexp-match? #px"(^|\\s)bg(\\s|$)" (image-alt b)) b))

;; One slide from a chunk. inherited: Marp's directives carried from slide to slide. Returns (values
;; slide losses inherited*).
;; seen: as region->blocks has it, and of a note that is a comment, 'comment and its words.
(define (chunk->slide t c id level inherited #:seen [seen void])
  (define mode (md-deck-mode t))
  (define raw (chunk-text t c))
  ;; pandoc shows no comment, so there one can only say in Marp's way how the slide looks
  (define-values (body stretches comment-notes dirs)
    (let-values ([(body stretches notes dirs) (take-comments raw)]) (if (eq? mode 'marp)
                                                                          (values body stretches notes dirs)
                                                                          (values body stretches '() (filter (lambda (d) (member (string-trim (car d) "_" #:right? #f) supported-directives)) dirs)))))
  (define inherited* (append inherited (filter (lambda (d) (not (string-prefix? (car d) "_"))) dirs)))
  (define local (for/hash ([d (in-list (append inherited* (filter (lambda (d) (string-prefix? (car d) "_")) dirs)))])
                  (values (string->symbol (string-trim (car d) "_" #:right? #f)) (cdr d))))
  (define deck-incremental? (truthy? (field (md-deck-fields t) "incremental")))
  (define regions (regions-of body (for/list ([s (in-list stretches)]) (cons (car s) (+ (md-chunk-start c) (cdr s)))) mode deck-incremental?))
  (define next! (counter))
  (define losses '())
  (define (lose! l) (set! losses (cons l losses)))
  ;; each region's blocks, steps running on through the slide
  (define-values (main notes columns)
    (for/fold ([main '()] [notes '()] [cols (hash)] [step 0] [pauses 0] #:result (values main notes cols))
              ([r (in-list regions)])
      ;; a pause shows what follows it one step after everything before it
      (define base (if (> (region-step r) pauses) (add1 step) step))
      (define-values (bs ls last) (region->blocks r base next! seen))
      (for ([l (in-list ls)]) (lose! (struct-copy flow-loss l [node id])))
      (match (region-kind r)
        ['main (values (append main bs) notes cols last (region-step r))]
        ['notes (values main (append notes (map (lambda (b) (with-step b 0)) bs)) cols step pauses)]
        [(list 'column n) (values main notes (hash-update cols n (lambda (old) (append old bs)) '()) last (region-step r))])))
  ;; Marp backgrounds
  (define backgrounds (filter background-of main))
  (define bg (and (pair? backgrounds) (car backgrounds)))
  (when (> (length backgrounds) 1) (lose! (flow-loss id 'background "Only the first of several backgrounds is shown.")))
  ;; the title: a first heading
  (define-values (title rest*)
    (match (filter (lambda (b) (not (background-of b))) main)
      [(cons (? para? h) rest) #:when (heading-level (para-role h)) (values h rest)]
      [others (values #f others)]))
  (define title-level (and title (heading-level (para-role title))))
  (define column-bodies (for/list ([n (in-list (sort (hash-keys columns) <))]) (hash-ref columns n)))
  (define section? (and title (null? rest*) (null? column-bodies)
                        (or (eq? mode 'marp) (and level title-level (< title-level level)) (null? rest*))))
  (define lead? (regexp-match? #px"\\blead\\b" (hash-ref local 'class "")))
  (define layout
    (cond [(pair? column-bodies) 'two-content]
          [(and lead? title) 'title]
          [section? 'section]
          [title 'title-content]
          [else 'content]))
  (define fid (counter))
  (define frames
    (append
     (if title (list (frame (fid) 'title #f (frame-doc (list (struct-copy para title [role 'body]))) (hasheq 'level title-level))) '())
     (if (null? rest*) '() (list (frame (fid) (if (eq? layout 'title) 'subtitle 'body) #f (frame-doc rest*) (hasheq))))
     (for/list ([bs (in-list column-bodies)]) (frame (fid) 'body #f (frame-doc bs) (hasheq)))))
  (define all-notes (append notes (for/list ([n (in-list comment-notes)] [i (in-naturals)])
                                    (para (+ 1000000 i) (hasheq) 'body (list (run n no-marks))))))
  (for ([(k v) (in-hash local)] #:unless (member (symbol->string k) supported-directives))
    (lose! (flow-loss id 'directive (format "The Marp directive ~a is not supported yet." k))))
  (define attrs
    (for/fold ([a (hasheq)]) ([(k v) (in-hash local)] #:when (member (symbol->string k) supported-directives))
      (hash-set a k v)))
  (values (slide id layout frames (frame-doc all-notes)
                 (if bg (hash-set* attrs 'background-image (image-ref bg) 'background-words (image-alt bg) 'background-source (image-id bg)) attrs))
          (reverse losses)
          inherited*))


;; pandoc's title slide from the front matter.
(define (title-slide fields)
  (define title (field fields "title"))
  (and (string? title)
       (let* ([under (filter (lambda (key) (let ([v (field fields key)]) (and (string? v) (not (string=? v ""))))) '("subtitle" "author" "date"))]
              [lines (map (lambda (key) (field fields key)) under)])
         (slide 0 'title
                (append (list (frame 0 'title #f (frame-doc-of '("title") (list title)) (hasheq 'level 1)))
                        (if (null? lines) '() (list (frame 1 'subtitle #f (frame-doc-of under lines) (hasheq)))))
                empty-flow-doc (hasheq 'generated #t)))))

(define (level-said? v) (and (string? v) (string->number v) #t))
(define (md-get t)
  (define fields (md-deck-fields t))
  (define mode (md-deck-mode t))
  (define blocks (note-blocks t))
  (define level (slide-level-of mode fields blocks))
  (define-values (slides losses _)
    (for/fold ([ss '()] [ls '()] [inherited '()] #:result (values (reverse ss) ls inherited))
              ([c (in-list (slide-chunks t))] [i (in-naturals 1)])
      (define-values (s l inh) (chunk->slide t c i level inherited))
      (values (cons s ss) (append ls l) inh)))
  (define generated (and (eq? mode 'pandoc) (title-slide fields)))
  (define size (let ([s (field fields "size")]) (or (and (string? s) (deck-size s)) (deck-size "16:9"))))
  (define deck-losses
    (for/list ([k (in-list '("headingDivider" "style" "math"))]
               #:when (field fields k) #:unless (and (string=? k "headingDivider") (level-said? (field fields k))))
      (flow-loss #f 'directive (format "The Marp setting ~a is not supported yet." k))))
  (slides-view
   (make-deck (if generated (cons generated slides) slides)
              #:size size
              #:theme (let ([th (field fields "theme")]) (if (string? th) (string->symbol th) 'default))
              #:meta (for/fold ([m (hasheq 'mode mode)]) ([k (in-list '("title" "paginate" "header" "footer" "class" "backgroundColor" "color" "author" "date"))]
                                                           #:when (field fields k))
                       (hash-set m (string->symbol k) (field fields k))))
   (append deck-losses losses)))

;; ---- put: order and deletion back into the text ---------------------------------------------------

;; Why the slides of this deck cannot be reordered through the deck, or #f. A Marp directive written
;; in a slide without an underscore carries to the slides after it, so moving slides would change how
;; others look; such a deck is reordered in its text (#803 writes the carried settings out instead).
(define (md-deck-reorder-refusal t)
  (and (for/or ([c (in-list (slide-chunks t))])
         (define-values (_ __ ___ dirs) (take-comments (chunk-text t c)))
         (for/or ([d (in-list dirs)]) (not (string-prefix? (car d) "_"))))
       "This deck sets Marp directives inside slides that carry to the slides after them, so moving slides would change other slides. Reorder it in the text."))

(define (md-put t d)
  (define old (slides-view-deck (md-get t)))
  (define old-ids (map slide-id (deck-slides old)))
  (define new-ids (map slide-id (deck-slides d)))
  (for ([s (in-list (deck-slides d))])
    (unless (equal? s (deck-slide old (slide-id s)))
      (raise-arguments-error 'md-slides-lens "a Markdown deck is edited as text: only the order of its slides, and deleting slides, go back through the deck"
                             "slide" (slide-id s))))
  (when (and (memv 0 old-ids) (not (and (pair? new-ids) (= (car new-ids) 0))))
    (raise-arguments-error 'md-slides-lens "the title slide comes from the front matter and stays first"))
  (cond
    [(equal? old-ids new-ids) t]
    [(md-deck-reorder-refusal t) => (lambda (why) (raise-arguments-error 'md-slides-lens why))]
    [else
     (define chunks (md-deck-chunks t))
     (define slide-cs (slide-chunks t))                       ; slide i (from 1) is (list-ref slide-cs (sub1 i))
     (define order (filter positive? new-ids))
     (define texts (for/list ([id (in-list order)]) (chunk-text t (list-ref slide-cs (sub1 id)))))
     ;; the separators between slides, in their places; the last one is the text's own ending
     (define seps (map md-chunk-sep (filter (lambda (c) (memq c slide-cs)) chunks)))
     (define n (length texts))
     ;; a slide that moves keeps a blank line before the next separator (else `text` then `---` would be
     ;; a heading), and the last one ends as the text ended
     (define tail (let ([m (regexp-match #px"\\s*$" (chunk-text t (last slide-cs)))]) (if (string=? (car m) "") "" (car m))))
     (define (trim s) (string-trim s #:left? #f))
     (define gap (if (regexp-match? #rx"\r\n" (md-deck-text t)) "\r\n\r\n" "\n\n"))
     (define body
       (string-append*
        (for/list ([s (in-list texts)] [i (in-naturals)])
          (if (< i (sub1 n)) (string-append (trim s) gap (list-ref seps i)) (string-append (trim s) tail)))))
     (define text (string-append (substring (md-deck-text t) 0 (md-deck-head t))
                                 (blank-prefix t)
                                 body))
     (read-md-deck text)]))

;; A blank first chunk (between the front matter and the first rule) stays in front.
(define (blank-prefix t)
  (define cs (md-deck-chunks t))
  (if (and (pair? cs) (blank? (chunk-text t (car cs))))
      (string-append (chunk-text t (car cs)) (md-chunk-sep (car cs)))
      ""))

(define md-slides-lens
  (make-slides-lens #:name 'markdown-slides #:get md-get #:put md-put #:capabilities '(put-order)))
