#lang racket/base
;; How Markdown looks in a text view, as decorations of its text: Formatted, with the marks hidden or shown as what they mean,
;; and Source, with every character there.
;;
;; formatted-look goes through the whole document, so it runs in the background (markdown.rkt). source-look and look-headings
;; make nothing anew: they read what formatted-look made, which moves with every edit.
(require racket/contract/base racket/list racket/match racket/promise (only-in racket/string string-join string-normalize-spaces string-split)
         (only-in "../rally/rally/editor.rkt" decoration-from decoration-kind decoration-set decoration-set->list decoration-set?
                  decoration-source/c decoration-spec decoration-to decorations-in hide-range inline-image line-decoration replace-range
                  rope? rope-ref-string shown-as-content style-range styled-style styled? text-style)
         (only-in "../rackmac-kernel/main.rkt" document-record-derived document-record-value document-record?) (only-in "../rackmac-kernel/part/text.rkt" document-text)
         (only-in "../rally/rally/editor.rkt" inline-view) (only-in "../rally/rally/element.rkt" inputs) (only-in "markdown-diagram.rkt" diagram-in-text-type diagram-of) (only-in "markdown-view.rkt" view-block? view-in-text-type view-words) (only-in "markdown-chart.rkt" chart-block? chart-in-text-type chart-of) (only-in "markdown-table.rkt" table-in-text-type table-shown?) (only-in "text-picture.rkt" names-local-picture? picture-in-text-type)
         (only-in "../rally/rally/draw.rkt" render-picture stroke-line! stroke-rounded-rect!)
         (prefix-in md: "../rackmac-markdown/main.rkt") (only-in "../rackmac-markdown/headings.rkt" [inlines->text md:inlines->text])
         (only-in "../rackmac-markdown/entities.rkt" match-entity) "../rackmac-code/main.rkt" "../rackmac-markdown/footnotes.rkt" (only-in "../rackmac-markdown/outline.rkt" item-line-form item-line-keyword outline-item-item outline-item-pos outline-items) (only-in "../rackmac-markdown/tables.rkt" blocks-in))
(provide (contract-out [formatted-look (-> md:document? decoration-set?)]
                       ;; What a note's look says of a place, without a parse: a menu asks at every key whether its commands apply. Empty until there is a look
                       [look-at (-> document-record? exact-nonnegative-integer? list?)]
                       [link-in-brackets-at? (-> document-record? exact-nonnegative-integer? boolean?)]
                       [inlines-look (-> string? (listof md:inline?) decoration-set?)]
                       [source-look (-> decoration-set? decoration-source/c)]
                       [heading-marks (-> decoration-set? decoration-set?)]      ; of a look, all that look-headings needs
                       [look-headings (-> decoration-set? rope? (listof (list/c (integer-in 1 6) string? exact-nonnegative-integer?)))]))

;; ---- styles -----------------------------------------------------------------------------------------

;; Names are the theme's. What a theme has no name for is said here, with its colours by name.
(define (six-heading-styles) (for/vector ([size (in-list '(1.6 1.4 1.2 1.1 1 1))]) (text-style #:weight 'bold #:size size)))
(define heading-styles (six-heading-styles))
;; A heading in a quote or in an item of a list looks the same, and is not in the outline: what is under it cannot be moved or collapsed as a section (rackmac #413).
(define inner-heading-styles (six-heading-styles))      ; known apart by eq?, as heading-level-of does
(define struck (text-style #:strike 'line))
(define reference (text-style #:color 'accent))
(define source (text-style #:family 'code #:size 1))
(define code (text-style #:family 'code #:background 'window))
;; Those of a program's file (rackmac-parts/code). None makes a letter wider or higher.
(define code-grey (text-style #:color 'text-2))
(define code-styles (hasheq 'comment code-grey 'string 'string 'constant 'string 'keyword 'keyword 'name 'keyword))
(define list-indent 14)      ; pixels, for each list that a list is in, beside the blanks that are typed there

;; The box of a task, drawn, since the system shows the character of a ticked one as an emoji. The grey is seen on a light and on a
;; dark ground, as a picture has no theme. Made when a note first has one: there is nothing to draw with before the program runs.
(define grey "#808080")
(define (box description . lines)     ; each (list x1 y1 x2 y2)
  (delay/sync
   (inline-image #:width 14 #:height 13 #:description description
                 (render-picture 14 13 #:scale 4       ; fine enough for any screen
                                 (lambda (g)
                                   (stroke-rounded-rect! g grey 1.2 1.5 1.2 11 11 2)
                                   (for ([line (in-list lines)]) (apply stroke-line! g grey 1.5 line)))))))
(define open-box (box "to do"))
(define done-box (box "done" '(4 7.2 6.2 9.4) '(6.2 9.4 10.2 4.8)))
(define cancelled-box (box "cancelled" '(4.6 4.6 9.4 9.4) '(9.4 4.6 4.6 9.4)))
(define begun-box (box "in progress" '(4.4 7 9.6 7)))
(define (task-box state)
  (force (case state [(done) done-box] [(cancelled) cancelled-box] [(in-progress) begun-box] [else open-box])))

;; ---- Formatted --------------------------------------------------------------------------------------

(define (formatted-look doc)
  (define blocks (md:document-children doc))
  (define notes (document-footnotes doc))
  (look-of (md:document-text doc) (lambda (block! _inline!) (for-each block! blocks)) blocks
           (lambda (mark) (let ([its (footnote-of notes mark)]) (values (and its (raised (footnote-number its))) (footnote-start? notes mark))))))
;; That of inlines alone, in a text that has their places: the cells of a table (markdown-table.rkt). A footnote's mark has the number there that it is written with.
(define (inlines-look text inlines)
  (look-of text (lambda (_block! inline!) (for-each inline! inlines))))

(define (as-written mark)
  (define label (md:footnote-ref-label mark))
  (values (and (regexp-match? #px"^[1-9][0-9]*$" label) (raised (string->number label))) #f))

;; go: is given what notes how a block looks, and an inline. its-blocks: those of the note; a table or a chart that is one of them, or in a list or a quote, shows as such.
;; number-of: the mark of a footnote -> what shows for it, or #f where it shows as typed, and whether the footnote's words begin there.
(define (look-of text go [its-blocks '()] [number-of as-written])
  (define blocks (blocks-in its-blocks))
  (define n (string-length text))
  (define made '())           ; styles, in any order
  (define hidden '())         ; (cons from to) of marks that say nothing once what they mean is shown
  (define replaced '())       ; (list from to shown style), which shows a mark as another text or a picture
  (define around #f)          ; the style of the innermost words round an inline: what is shown for a mark has none by itself
  (define kept '())           ; (cons from to) of marks that are hidden though their line then has nothing: those around a block of code, and under a heading
  (define pictures (make-hash))   ; the target of a picture -> how many of them there were
  (define views (filter table-shown? blocks))
  (define charts (filter chart-block? blocks))
  (define asked (filter view-block? blocks))
  (define stands '())         ; (cons from to) of what shows as something else, on lines of its own
  (define outermost (for/hasheq ([b (in-list its-blocks)] #:when (md:heading? b)) (values b #t)))
  (define states (section-states text its-blocks))
  (define said-by-section? #f)      ; whether the heading that is being looked at is in there
  (define diagrams            ; (cons block flowchart), of those that are understood
    (for*/list ([b (in-list blocks)] [f (in-value (diagram-of text b))] #:when f) (cons b f)))
  (define shaded '())         ; the starts of the lines of blocks of code
  (define hangs (make-hasheqv))   ; the start of a line -> where its text starts, after the marks of its lists and quotes
  (define depths (make-hasheqv))  ; the start of a line -> how many lists its own list is in

  (define (style! from to style) (when (< from to) (set! made (cons (style-range from to style) made))))
  (define (hide! from to) (when (< from to) (set! hidden (cons (cons from to) hidden))))
  (define (replace! from to shown [style 'dim]) (when (< from to) (set! replaced (cons (list from to shown style) replaced))))
  (define (stand! b shown)
    (set! stands (cons (cons (md:block-start b) (md:block-end b)) stands))
    (replace! (md:block-start b) (md:block-end b) shown))
  (define (blank? i) (and (< -1 i n) (memv (string-ref text i) '(#\space #\tab)) #t))
  (define (break? i) (memv (string-ref text i) '(#\newline #\return)))
  (define (past-blanks i) (if (blank? i) (past-blanks (add1 i)) i))
  (define (before-blanks i) (if (blank? (sub1 i)) (before-blanks (sub1 i)) i))
  (define (line-start i) (if (or (zero? i) (break? (sub1 i))) i (line-start (sub1 i))))
  (define (line-end i) (if (or (= i n) (break? i)) i (line-end (add1 i))))
  (define (hang! mark text-start) (hash-update! hangs (line-start mark) (lambda (old) (max old text-start)) 0))

  (define (each-line from to f)       ; is given the start of each line that has some of from..to
    (let loop ([start (line-start from)])
      (when (< start to)
        (f start)
        (define end (line-end start))
        (when (< end n) (loop (add1 end))))))
  (define (inlines! style children)
    (define outer around)
    (set! around style)
    (for-each inline! children)
    (set! around outer))

  ;; What is before the first child of an inline and after its last is its marks. One with nothing in it keeps them.
  (define (marks! x children)
    (cond
      [(null? children) (style! (md:inline-start x) (md:inline-end x) 'dim)]
      [else (hide! (md:inline-start x) (md:inline-start (first children)))
            (hide! (md:inline-end (last children)) (md:inline-end x))]))
  (define (inline! x)
    (define from (md:inline-start x))
    (define to (md:inline-end x))
    (define (within! style children)
      (style! from to style)
      (marks! x children)
      (inlines! style children))
    (cond
      [(md:strong? x) (within! 'strong (md:strong-children x))]
      [(md:emph? x) (within! 'emphasis (md:emph-children x))]
      [(md:strike? x) (within! struck (md:strike-children x))]
      [(md:link? x) (within! 'link (md:link-children x))]
      [(and (md:image? x) (names-local-picture? (md:image-dest x))) (picture! x)]
      [(md:image? x) (within! 'link (md:image-children x))]
      [(md:code-span? x)
       (style! from to code)
       (for ([t (in-list (md:inline-tokens x))]) (hide! (md:token-start t) (md:token-end t)))]
      [(md:wiki-link? x)
       (style! from to 'link)
       (define pipe (findf (lambda (t) (eq? (md:token-role t) 'wiki-pipe)) (md:inline-tokens x)))
       (when pipe (hide! from (md:token-end pipe)))     ; its alias stands for it
       (for ([t (in-list (md:inline-tokens x))]) (hide! (md:token-start t) (md:token-end t)))]
      [(md:state-keyword? x) (unless said-by-section? (style! from to 'keyword))]
      [(or (md:tag? x) (md:date-ref? x)) (style! from to reference)]
      [(md:footnote-ref? x)
       (define-values (number words-here?) (number-of x))
       (when number (replace! from (if words-here? (add1 to) to) number reference))]      ; with the colon
      ;; a line break in the cell of a table can only be typed so; it is one sign there, and takes no line of its own
      [(and (md:raw-html? x) (regexp-match? #px"^<(?i:br)\\s*/?>$" (substring text from to))) (replace! from to "\u21B5")]
      [(md:raw-html? x) (style! from to 'dim)]
      [else (escapes! (md:inline-tokens x))]))
  ;; In the place of the words that name it. One that is there twice needs two names, and one of them stays the same when another is put before it.
  (define (picture! x)
    (define target (md:image-dest x))
    (define before (hash-ref pictures target 0))
    (hash-set! pictures target (add1 before))
    (replace! (md:inline-start x) (md:inline-end x)
              (inline-view (inputs picture-in-text-type #:key (list 'picture target before) #:target target #:words (md:inlines->text (md:image-children x))))))
  (define (escapes! tokens)
    (for ([t (in-list tokens)])
      (define from (md:token-start t))
      (define to (md:token-end t))
      (case (md:token-role t)
        [(escape) (hide! from to)]
        [(hard-break-marker) (when (eqv? (string-ref text from) #\\) (hide! from to))]      ; the other kind is spaces, which nobody sees
        [(entity) (let-values ([(meant _end) (match-entity text from to)])
                    (when (and meant (for/and ([c (in-string meant)]) (or (char-graphic? c) (char-blank? c)))) (replace! from to meant around)))]
        [else (void)])))

  (define (heading-mark! t first?)
    (define from (md:token-start t))
    (define to (md:token-end t))
    (if first? (hide! from (past-blanks to)) (hide! (before-blanks from) to)))
  ;; depth: how many lists the item's own list is in
  (define (item! item depth)
    (define tokens (md:block-tokens item))
    (define (its role) (findf (lambda (t) (eq? (md:token-role t) role)) tokens))
    (define bullet (its 'bullet))
    (define task (its 'task-marker))
    (define text-start
      (for/fold ([end (md:list-item-marker-end item)]) ([t (in-list tokens)])
        (define from (md:token-start t))
        (define to (md:token-end t))
        (case (md:token-role t)
          [(bullet) (unless task (replace! from to "\u2022"))]
          [(task-marker)       ; the box stands for the bullet too
           (replace! (if bullet (md:token-start bullet) from) to (task-box (md:list-item-task item)))])
        (max end to)))
    (hang! (md:block-start item) (past-blanks text-start))
    (when (memq (md:list-item-task item) '(done cancelled)) (style! text-start (md:block-end item) 'dim))
    (when (> depth 0) (each-line (md:block-start item) (md:block-end item) (lambda (start) (hash-update! depths start (lambda (old) (max old depth)) 0))))
    (for ([b (in-list (md:list-item-children item))]) (block! b (add1 depth))))
  (define (block! b [depth 0])
    (define from (md:block-start b))
    (define to (md:block-end b))
    (define tokens (md:block-tokens b))
    (define (dim-tokens!) (for ([t (in-list tokens)]) (style! (md:token-start t) (md:token-end t) 'dim)))
    (cond
      [(md:heading? b)
       (define style (vector-ref (if (hash-ref outermost b #f) heading-styles inner-heading-styles) (sub1 (md:heading-level b))))
       (define underline (and (md:heading-setext? b) (findf (lambda (t) (eq? (md:token-role t) 'setext-underline)) tokens)))
       (style! from (if underline (sub1 (line-start (md:token-start underline))) to) style)
       ;; A dash or two under a line may be the start of a list, so they show.
       (if (md:heading-setext? b)
           (if (and underline (>= (- (md:token-end underline) (md:token-start underline)) 3))
               (set! kept (cons (cons (md:token-start underline) (md:token-end underline)) kept))
               (dim-tokens!))
           (for ([t (in-list (filter (lambda (t) (eq? (md:token-role t) 'heading-marker)) tokens))] [i (in-naturals)])
             (heading-mark! t (zero? i))))
       (define state (hash-ref states (line-start from) 'as-parsed))
       (set! said-by-section? (not (eq? state 'as-parsed)))
       (inlines! style (md:block-inlines b))
       (set! said-by-section? #f)
       (define words (md:heading-segments b))
       (when (and (string? state) (pair? words))
         (define start (md:segment-source-start (first words)))
         (define end (+ start (string-length state)))
         (when (and (<= end n) (string=? (substring text start end) state)) (style! start end 'keyword)))]
      [(md:paragraph? b) (for-each inline! (md:block-inlines b))]
      [(md:list-block? b) (for ([item (in-list (md:list-block-children b))]) (item! item depth))]
      [(md:block-quote? b)
       (for ([t (in-list tokens)] #:when (eq? (md:token-role t) 'quote-marker))
         (replace! (md:token-start t) (md:token-end t) "\u258f")
         (hang! (md:token-start t) (past-blanks (md:token-end t))))
       (for ([b (in-list (md:block-quote-children b))]) (block! b depth))]
      [(md:thematic-break? b) (replace! from (min to (line-end from)) (make-string 24 #\u2500))]
      [(and (md:code-block? b) (memq b charts))
       (stand! b (inline-view (inputs chart-in-text-type #:key (list 'chart (index-of charts b eq?)) #:chart (chart-of text blocks b))))]
      [(and (md:code-block? b) (memq b asked))
       (stand! b (inline-view (inputs view-in-text-type #:key (list 'view (index-of asked b eq?) (view-words text b)) #:query (view-words text b) #:index (index-of asked b eq?))))]
      [(assq b diagrams)
       => (lambda (its) (stand! b (inline-view (inputs diagram-in-text-type #:key (list 'diagram (index-of diagrams its eq?)) #:flowchart (cdr its)))))]
      [(md:code-block? b)
       (style! from to 'code)
       (dim-tokens!)
       (unless (null? (md:code-block-lines b))       ; or its marks are all there is to see
         (for ([t (in-list tokens)] #:when (eq? (md:token-role t) 'fence))
           (set! kept (cons (cons (md:token-start t) (md:token-end t)) kept))))
       (each-line from to (lambda (start) (set! shaded (cons start shaded))))
       (for ([s (in-list (code-colours text b))]) (style! (first s) (second s) (third s)))]
      [(and (md:table? b) (memq b views))
       (define number (index-of views b eq?))
       (stand! b (inline-view (inputs table-in-text-type #:key (list 'table number) #:number number #:look inlines-look)))]
      [(md:table? b)       ; its columns line up as they are typed
       (style! from to 'code)
       (dim-tokens!)
       (for ([cells (in-list (cons (md:table-head b) (md:table-rows b)))])
         (for ([cell (in-list cells)])
           (escapes! (md:block-tokens cell))
           (for-each inline! (md:block-inlines cell))))]
      [else (style! from to 'dim)]))      ; HTML, front matter and the targets of links
  (go block! inline!)

  ;; The marks of a list or a quote before the further lines of a table are part of what the table stands for.
  (define in-stand?
    (let ([all (list->vector (sort stands < #:key car))])
      (lambda (i) (let find ([low 0] [high (vector-length all)])
                    (and (< low high)
                         (let* ([mid (quotient (+ low high) 2)] [s (vector-ref all mid)])
                           (cond [(<= i (car s)) (find low mid)] [(>= i (cdr s)) (find (add1 mid) high)] [else #t])))))))
  ;; A line never loses all it has: while only its marks are typed they show.
  (define (only-in-line? from to)
    (and (= (past-blanks (line-start from)) from) (= (before-blanks (line-end from)) (max from (before-blanks to)))))
  (define hides
    (for/list ([h (in-list (joined hidden))] #:unless (in-stand? (car h)))
      (match-define (cons from to) h)
      (if (only-in-line? from to) (style-range from to 'dim) (hide-range from to))))
  (define lines
    (for/list ([(start text-start) (in-hash hangs)] #:unless (in-stand? start))
      (line-decoration start #:wrap-prefix (as-wide (substring text start text-start)))))
  ;; The blanks before the mark of a list in a list are narrow in a font for reading.
  (define indents
    (for/list ([(start depth) (in-hash depths)] #:unless (in-stand? start)) (line-decoration start #:indent-start (* list-indent depth))))
  (decoration-set
   (append made hides lines indents
           (for/list ([r (in-list replaced)] #:unless (in-stand? (first r))) (replace-range (first r) (second r) (third r) #:style (fourth r)))
           (for/list ([f (in-list kept)]) (hide-range (car f) (cdr f)))
           (for/list ([start (in-list shaded)]) (line-decoration start #:style code)))))

;; Where a section says itself which words are states, as in `## Hiring {workflow="OPEN | | HIRED |"}`: the start of each heading's line -> its state, or #f (rackmac #812).
;; Nothing for any other note, whose headings the parser has read by the words of the note.
(define (section-states text blocks)
  (if (and (pair? blocks) (regexp-match? #rx"(?m:^[ >]*#.*{[^\n]*workflow)" text))
      (for/hasheqv ([i (in-list (outline-items text))] #:when (eq? (item-line-form (outline-item-item i)) 'heading)) (values (outline-item-pos i) (item-line-keyword (outline-item-item i))))
      (hasheqv)))

;; The words of a block of code whose first line names a language that Rackmac knows: (list from to style) each.
(define (code-colours text b)
  (define said (string-split (or (md:code-block-info b) "")))
  (define language (and (pair? said) (language-of-word (first said))))
  (define lines (if language (md:code-block-lines b) '()))      ; (list from to blanks), without the marks of a list or a quote round the block
  (define words (for/list ([l (in-list lines)]) (regexp-replace #rx"[\r\n]+$" (substring text (first l) (second l)) "")))
  ;; both in order; a string or a comment can go over several lines
  (let loop ([spans (if language (code-spans language (string-join words "\n")) '())] [lines lines] [words words] [at 0] [made '()])
    (cond
      [(or (null? spans) (null? lines)) made]
      [else
       (match-define (list from to kind) (first spans))
       (define end (+ at (string-length (first words))))
       (define shift (- (first (first lines)) at))
       (define more (if (< (max from at) (min to end)) (cons (list (+ shift (max from at)) (+ shift (min to end)) (hash-ref code-styles kind)) made) made))
       (if (<= to end)
           (loop (rest spans) lines words at more)
           (loop spans (rest lines) (rest words) (add1 end) more))])))

;; The ranges in order, with those that touch as one: the caret passes them in one step.
(define (joined ranges)
  (for/fold ([out '()] #:result (reverse out)) ([r (in-list (sort ranges < #:key car))])
    (match out
      [(cons (cons from to) before) #:when (<= (car r) to) (cons (cons from (max to (cdr r))) before)]
      [_ (cons r out)])))

;; Before the further rows of a line: about as wide as its marks are when shown, and the bars of its quotes again.
(define (as-wide marks)
  (for/fold ([s (regexp-replace #px"(?:[-+*]\\s+)?\\[.\\]" marks "\u2003")])
            ([change (in-list '((#rx">" "\u258f") (#rx"[.)]" "\u2008") (#px"[-+*\\w]" "\u2002") (#rx"\t" "    ")))])
    (regexp-replace* (first change) s (second change))))

;; ---- Source -----------------------------------------------------------------------------------------

;; Every character, in one size and the code font. The marks that Formatted hides or replaces are dimmed.
(define ((source-look formatted) _text from to)
  (define marks
    (for*/list ([d (in-list (decorations-in formatted from to))]
                [shown (in-value (case (decoration-kind d)
                                   [(mark) d]
                                   [(replace) (style-range (decoration-from d) (decoration-to d) 'dim)]
                                   [else #f]))]
                #:when shown)
      shown))
  (if (< from to) (cons (style-range from to source #:priority 1) marks) marks))
;; ---- at a place ------------------------------------------------------------------------------------

;; The decorations that a place is in or at an end of.
(define (look-at record position)
  (define look (hash-ref (document-record-derived record) 'markdown-look #f))
  (if (decoration-set? look)
      (filter (lambda (d) (<= (decoration-from d) position (decoration-to d))) (decorations-in look (max 0 (sub1 position)) (add1 position)))
      '()))
(define (link-in-brackets-at? record position)
  (define text (document-text (document-record-value record)))
  (for/or ([d (in-list (look-at record position))])
    (define spec (decoration-spec d))
    (and (eq? (decoration-kind d) 'mark) (styled? spec) (eq? (styled-style spec) 'link) (< (decoration-from d) (decoration-to d))
         (string=? (rope-ref-string text (decoration-from d) (add1 (decoration-from d))) "["))))

;; ---- the headings -----------------------------------------------------------------------------------

;; The headings of a look, and what is shown in place of the marks in them. It is much smaller than the look, and moves with the text as that does.
(define (heading-marks look)
  (define headings (filter heading-level-of (decoration-set->list look)))
  (decoration-set (append headings (append* (for/list ([d (in-list headings)]) (replaced-in look (decoration-from d) (decoration-to d)))))))
(define (replaced-in look from to) (filter (lambda (d) (eq? (decoration-kind d) 'replace)) (decorations-in look from to)))

;; Each heading's level, its words without the marks, and where it starts. A heading with no words yet is left out. look: one, or the marks of its headings.
(define (look-headings look text)
  (for*/list ([d (in-list (decoration-set->list look))]
              [level (in-value (heading-level-of d))]
              #:when level
              [words (in-value (words-in text (decoration-from d) (decoration-to d) (replaced-in look (decoration-from d) (decoration-to d))))]
              #:unless (string=? words ""))
    (list level words (decoration-from d))))
(define (heading-level-of d)
  (define spec (decoration-spec d))
  (define i (and (eq? (decoration-kind d) 'mark) (styled? spec)
                 (for/first ([s (in-vector heading-styles)] [i (in-naturals)] #:when (eq? s (styled-style spec))) i)))
  (and i (add1 i)))
(define (words-in text from to marks)
  (define-values (pieces last)
    (for/fold ([pieces '()] [at from]) ([m (in-list marks)])
      (define spec (decoration-spec m))
      (define shown (and spec (shown-as-content spec)))      ; a sign that is written as its name
      (values (list* (if (string? shown) shown "") (rope-ref-string text at (max at (decoration-from m))) pieces) (max at (min to (decoration-to m))))))
  (string-normalize-spaces (apply string-append (reverse (cons (rope-ref-string text last to) pieces)))))
