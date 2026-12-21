#lang racket/base
;; Editing a Markdown note in the Formatted view, whose markup is hidden (md-engine-styles.rkt's
;; hidden-spans): the edit planner of the 'markdown kind (edit-planners.rkt), so Backspace,
;; Delete, deleting a selection (Cut too, text-engine/document.rkt) and typing over one leave valid
;; Markdown, as a word processor leaves its formatting whole. The rules (docs/PRODUCT.md, "Two views of a Markdown document"):
;;
;;   - Only visible characters are deleted. A delimiter (`**`, `[`, `](url)`) goes only with its
;;     span, when every visible character of the span is deleted: deleting the last letter of a
;;     bold word removes its `**` too; deleting across `**bold** plain` from inside the word to the
;;     plain text keeps both `**`.
;;   - A line's block prefix (a heading's `## `, a bullet, a quote's `> `, a checkbox) goes when
;;     its line's break is deleted (the lines join, the first keeps its block: as Word's paragraphs
;;     merge into the first's style), or when the whole line is deleted.
;;   - Backspace at the start of a line's text, just after its hidden prefix, removes the innermost
;;     piece of the prefix (a checkbox, then the bullet; a heading's `## `; one `> `): the block
;;     becomes body text as Word's Backspace on a bullet or a heading does. Elsewhere Backspace and
;;     Delete delete one visible character, never half a delimiter.
;;   - A skip line (a code fence, a setext underline, a rule) is never half deleted: Backspace just
;;     after a rule deletes the rule; after a code block or a setext heading it moves the caret into
;;     the block without deleting; Delete at the end of the line before one does the same forward.
;;     A selection deletes a skip line only when it holds the whole line and its break.
;;   - Typing a space at the end of a styled word (the caret inside its closing `**`) types it after
;;     the delimiter, and at the start of one (the caret after its opening `**`) before it: a space
;;     inside the delimiters would end the formatting (`**bold **` is not bold).
;; Everything a plan makes is one transaction, so one undo step. Nothing in Source, nothing for a
;; state that is not a Markdown note.
(require racket/list
         "../../text-lib.rkt" "../../text-engine/view-kinds.rkt" "../../text-engine/caret-stops.rkt"
         (only-in "../../text-engine/view-core.rkt" view-clipboard-owner)
         (only-in "../../text-engine/edit-planners.rkt" register-edit-planner! register-clipboard-filter!)
         (only-in "../../text-engine/structure.rkt" state-has-structure? state-structure structure-provider structure-root
                  structure-provider-name)
         (only-in "md-engine-styles.rkt" state-source-view? hidden-spans)
         (prefix-in md: "../../../rackmac-markdown/main.rkt"))
(provide md-plan md-visible-deletion md-visible-text md-copy-text md-paste-text)

(define (formatted-doc s)
  (and (state-has-structure? s)
       (not (state-source-view? s))
       (let ([st (state-structure s)])
         (and (eq? (structure-provider-name (structure-provider st)) 'markdown) (structure-root st)))))

;; ---- the spans the parse gives --------------------------------------------------------------------

;; What is near an edit, without walking the whole note: the items of an ordered sequence (a note's
;; top-level blocks, a paragraph's inlines) that meet [from, to], found by binary search over a vector
;; made once per parse.
(define seq-index (make-weak-hasheq))         ; document or leaf block -> vector of its items
(define (meeting key items start end from to)
  (define v (or (hash-ref seq-index key #f)
                (let ([v (list->vector (items))]) (hash-set! seq-index key v) v)))
  (define n (vector-length v))
  ;; the first item that ends at or after from
  (define i0 (let loop ([a 0] [b n])
               (if (< a b)
                   (let ([m (quotient (+ a b) 2)])
                     (if (< (end (vector-ref v m)) from) (loop (add1 m) b) (loop a m)))
                   a)))
  (for/list ([i (in-range i0 n)] #:break (> (start (vector-ref v i)) to)) (vector-ref v i)))
(define (top-blocks-meeting doc from to)
  (meeting doc (lambda () (md:document-children doc)) md:block-start md:block-end from to))
(define (inlines-meeting b from to)           ; b: a paragraph or a heading
  (meeting b (lambda () (md:block-inlines b)) md:inline-start md:inline-end from to))

;; hidden-spans over [from, to], given only the top-level blocks there: the same spans, without a walk of
;; every block in the note. #:prefix-only? leaves out top-level paragraphs, which have no prefix (a long
;; paragraph is then not walked to find a line's prefix).
(define (near-hidden-spans doc from to #:prefix-only? [prefix-only? #f])
  (define bs (top-blocks-meeting doc from to))
  (hidden-spans (struct-copy md:document doc [children (if prefix-only? (filter (lambda (b) (not (md:paragraph? b))) bs) bs)])
                from to))

;; The inline nodes that have markup of their own, over [from, to): a list of nodes.
(define (styled-inlines doc from to)
  (define acc '())
  (define (meets? a b) (and (<= a to) (>= b from)))
  (define (walk-inline x)
    (when (meets? (md:inline-start x) (md:inline-end x))
      (define kids
        (cond [(md:emph? x) (md:emph-children x)] [(md:strong? x) (md:strong-children x)]
              [(md:strike? x) (md:strike-children x)] [(md:link? x) (md:link-children x)]
              [(md:image? x) (md:image-children x)] [else '()]))
      (when (or (md:emph? x) (md:strong? x) (md:strike? x) (md:code-span? x) (md:link? x) (md:image? x) (md:wiki-link? x))
        (set! acc (cons x acc)))
      (for-each walk-inline kids)))
  (define (walk-block b)
    (when (meets? (md:block-start b) (md:block-end b))
      (cond
        [(or (md:paragraph? b) (md:heading? b)) (for-each walk-inline (inlines-meeting b from to))]
        [(md:document? b) (for-each walk-block (top-blocks-meeting b from to))]
        [(md:block-quote? b) (for-each walk-block (md:block-quote-children b))]
        [(md:list-block? b) (for-each walk-block (md:list-block-children b))]
        [(md:list-item? b) (for-each walk-block (md:list-item-children b))]
        [else (void)])))
  (walk-block doc)
  acc)

;; The hidden spans of the line holding p, from hidden-spans: (vector from to kind size).
(define (line-spans doc t p)
  (define ln (text-offset->line t p))
  (near-hidden-spans doc (text-line->offset t ln) (text-line-end t ln)))

;; The end of the line's block prefix: its hidden 'prefix spans and checkboxes from the line's start,
;; as far as they meet. ls when it has none.
(define (prefix-end s doc t ls)
  (define spans (let ([ln (text-offset->line t ls)])
                  (near-hidden-spans doc (text-line->offset t ln) (text-line-end t ln) #:prefix-only? #t)))
  (let loop ([p ls])
    (define sp (for/first ([v (in-list spans)] #:when (and (= (vector-ref v 0) p) (eq? (vector-ref v 2) 'prefix))) v))
    (define box (and (not sp) (checkbox-at s p)))
    (cond [sp (loop (vector-ref sp 1))]
          [box (loop box)]
          [else p])))
;; The end of a checkbox (a replace) starting at p, or #f.
(define (checkbox-at s p)
  (for*/first ([pr (in-list (state-decorations s))]
               [d (in-list (decorations-in (cdr pr) p (add1 p)))]
               #:when (and (eq? (decoration-kind d) 'replace) (= (decoration-from d) p)))
    (decoration-to d)))

;; The pieces of a line's prefix, innermost last: a list of (cons from to).
(define (prefix-pieces s doc t ls)
  (define spans (line-spans doc t ls))
  (let loop ([p ls] [acc '()])
    (define sp (for/first ([v (in-list spans)] #:when (and (= (vector-ref v 0) p) (eq? (vector-ref v 2) 'prefix))) v))
    (define box (and (not sp) (checkbox-at s p)))
    (cond
      [sp
       ;; one span may hold several markers that meet (`> - `): split at each marker's start
       (define pieces (split-prefix (editor-state-text s) p (vector-ref sp 1)))
       (loop (vector-ref sp 1) (append (reverse pieces) acc))]
      [box
       ;; the hidden space after a checkbox goes with it
       (define sp2 (for/first ([v (in-list spans)] #:when (and (= (vector-ref v 0) box) (eq? (vector-ref v 2) 'prefix))) v))
       (define end (if (and sp2 (regexp-match? #px"^\\s+$" (text-ref-string (editor-state-text s) box (vector-ref sp2 1))))
                       (vector-ref sp2 1)
                       box))
       (loop end (cons (cons p end) acc))]
      [else (reverse acc)])))
;; [a, b) cut before each marker character (`#`, `>`, `-`, `*`, `+`, a digit run), keeping the
;; spaces before a marker with it.
(define (split-prefix t a b)
  (define str (text-ref-string t a b))
  (define starts
    (let loop ([i 0] [acc '()] [in-marker? #f])
      (cond
        [(= i (string-length str)) (reverse acc)]
        [else
         (define c (string-ref str i))
         (define marker? (or (memv c '(#\# #\> #\- #\* #\+)) (char-numeric? c)))
         (cond
           [(and marker? (not in-marker?)) (loop (add1 i) (cons i acc) #t)]
           [else (loop (add1 i) acc (and marker? (not (memv c '(#\>)))))])])))
  (define cuts (remove-duplicates (cons 0 (cdr (if (null? starts) '(0) (cons 0 starts))))))
  (define ends (append (cdr cuts) (list (string-length str))))
  (for/list ([c (in-list cuts)] [e (in-list ends)] #:when (< c e)) (cons (+ a c) (+ a e))))

;; ---- deleting what is visible ---------------------------------------------------------------------

;; The edits that delete [from, to) of s as the Formatted view shows it (the rules above): a sorted
;; list of (list a b str), merged. str is "" but where a space moves out of delimiters.
(define (md-visible-deletion s doc from to)
  (let-values ([(es caret) (visible-deletion s doc from to from)]) es))

;; The deletion, with typed (a string, or #f) put where the first deleted character was: (values
;; edits caret), the caret mapped from the old position caret0.
;;   - A span whose visible characters are all deleted goes whole, except the one the typed text goes
;;     into (typing over a bold word types bold). With no typed text, no span is kept.
;;   - An escaped character goes with its hidden backslash (`\*`), a hard break's line break with its `\`.
;;   - Emphasis, strong and strike never begin or end with a space (`** word**` is not bold): a space
;;     left at a span's edge moves out of its delimiters, before the opening or after the closing ones,
;;     so what shows is unchanged; a span left with only spaces loses its delimiters.
(define (visible-deletion s doc from to caret0 #:typed [typed #f])
  (define t (editor-state-text s))
  (define len (text-length t))
  (define del (make-hasheqv))                ; position -> #t
  (define (del! a b) (for ([i (in-range (max 0 a) (min len b))]) (hash-set! del i #t)))
  (define (ch p) (text-char-ref t p))
  ;; the styled spans of the lines read (from the line before: an inner span of `***a***` that ends
  ;; before a deleted space joins, below), and those meeting the deletion
  (define wide (styled-inlines doc (text-line->offset t (max 1 (sub1 (text-offset->line t from))))
                               (text-line-end t (text-offset->line t (min to len)))))
  (define nodes (filter (lambda (x) (and (<= (md:inline-start x) to) (>= (md:inline-end x) from))) wide))
  ;; what is hidden there, read once from the parse (not a decoration lookup per character)
  ;; (from the line before: its hard break may go, below)
  (define lo (text-line->offset t (max 1 (sub1 (text-offset->line t (apply min from (map md:inline-start nodes)))))))
  (define hi (text-line-end t (text-offset->line t (min len (apply max to (map md:inline-end nodes))))))
  (define spans (list->vector (near-hidden-spans doc lo hi)))
  (define (span-at p)                         ; the hidden span over p, or #f
    (let loop ([a 0] [b (vector-length spans)])
      (and (< a b)
           (let* ([m (quotient (+ a b) 2)] [v (vector-ref spans m)])
             (cond [(< p (vector-ref v 0)) (loop a m)]
                   [(>= p (vector-ref v 1)) (loop (add1 m) b)]
                   [else v])))))
  ;; visible characters, and whole skip lines
  (for ([p (in-range from to)])
    (define h (span-at p))
    (cond
      [(not h) (hash-set! del p #t)]
      [(char=? (ch p) #\newline) (hash-set! del p #t)]
      [(memq (vector-ref h 2) '(line rule))
       (define ln (text-offset->line t p))
       (define ls (text-line->offset t ln)) (define le (text-line-end t ln))
       (when (or (and (<= from ls) (> to le)) (and (< from ls) (>= to le))) (hash-set! del p #t))]
      [else (void)]))
  ;; a fenced code block the selection holds only part of keeps its fence lines and the line breaks
  ;; around them: without its opening or closing fence the rest of the note would be code
  (define keep (if (for/or ([v (in-vector spans)]) (eq? (vector-ref v 2) 'line))   ; a fence near: else none
                   (fence-keep doc t from to)
                   '()))
  (define (unkeep!) (for ([p (in-list keep)]) (hash-remove! del p)))
  (unkeep!)
  ;; a deleted line break takes the next line's prefix (the lines join); a line deleted from its
  ;; start through its break takes its own
  (for ([p (in-range from (min to len))] #:when (and (char=? (ch p) #\newline) (hash-ref del p #f)))
    ;; what is hidden at the joined line's end goes too: a heading's closing `##`, a hard break's spaces
    (let ([h (and (> p 0) (span-at (sub1 p)))])
      (when (and h (eq? (vector-ref h 2) 'inline) (= (vector-ref h 1) p)
                 (regexp-match? #px"^[ \t]*#*[ \t]*$" (text-ref-string t (vector-ref h 0) p)))
        (del! (vector-ref h 0) p)))
    (define next (add1 p))
    (when (< next len)
      (define pe (prefix-end s doc t next))
      (del! next pe)
      ;; a skip line joined to the line before: all of it (a rule joined into text would be text)
      (when (state-skip-line? s next)
        (define le (text-line-end t (text-offset->line t next)))
        (when (<= le to) (del! next le)))))
  (let ([ls (text-line->offset t (text-offset->line t from))])
    (when (and (= from ls) (< ls len))
      (define le (text-line-end t (text-offset->line t ls)))
      (when (and (< le to) (hash-ref del le #f)) (del! ls (prefix-end s doc t ls)))))
  ;; a line whose text is all deleted loses its hard break, and the line before it the one at its
  ;; end: a hard break with no text after it is none, and its spaces or `\` would show
  (define (hard-break-at le)                 ; the hidden hard break ending at le: its start, or #f
    (define h (and (> le 0) (span-at (sub1 le))))
    (and h (eq? (vector-ref h 2) 'inline) (= (vector-ref h 1) le)
         (regexp-match? #px"^(?:[ \t]+|\\\\)$" (text-ref-string t (vector-ref h 0) le))
         (vector-ref h 0)))
  (define at0 (if (positive? (hash-count del)) (apply min (hash-keys del)) from))   ; where typed text goes
  (for ([ln (in-range (text-offset->line t from) (add1 (text-offset->line t (min to len))))])
    (define ls (text-line->offset t ln)) (define le (text-line-end t ln))
    (define own (hard-break-at le))
    (when (and (> le ls)
               (not (and typed (positive? (string-length typed)) (<= ls at0 le)))   ; typed into: not empty
               (for/and ([p (in-range ls (or own le))]) (or (hash-ref del p #f) (span-at p))))
      (when own (del! own le))
      (define before (and (> ls 0) (hard-break-at (sub1 ls))))
      (when (and before (not (hash-ref del (sub1 ls) #f))) (del! before (sub1 ls)))))
  (unkeep!)
  ;; an escaped character's hidden backslash goes with it (and a hard break's with its line break)
  (for ([p (in-list (hash-keys del))])
    (when (and (> p 0) (not (span-at p)) (span-at (sub1 p)) (char=? (ch (sub1 p)) #\\))
      (hash-set! del (sub1 p) #t)))
  ;; where typed text goes: the first deleted position, else from
  ;; (where the selection starts, when a code fence it holds kept the first positions: typed into
  ;; the paragraph it starts in, as Paste's escaping assumes, not into the code)
  (define at
    (let ([m (if (positive? (hash-count del)) (apply min (hash-keys del)) from)])
      (if (and typed (for/or ([k (in-list keep)]) (and (<= from k) (< k m)))) from m)))
  (define typing? (and typed (positive? (string-length typed))))
  ;; a paragraph break or a code fence typed into a span splits the span (below); an emptied span
  ;; never keeps one
  (define split? (and typing? (regexp-match? split-rx typed)))
  (define (holds-typed? x) (and typing? (not split?) (< (md:inline-start x) at (md:inline-end x))))
  ;; a span whose visible characters are all deleted goes whole, its delimiters too (one pass: an
  ;; inner span's visible characters are its outer span's, so no deletion here changes another's test)
  (for ([x (in-list nodes)] #:unless (holds-typed? x))
    (define a (md:inline-start x)) (define b (md:inline-end x))
    (define visible (for/list ([p (in-range a b)] #:unless (span-at p)) p))
    (when (and (pair? visible) (andmap (lambda (p) (hash-ref del p #f)) visible))
      (del! a b)))
  ;; spaces at a surviving span's edges move out of its delimiters, innermost span first, so a space
  ;; moved out of an inner span is seen at its outer span's edge and moves on. The typed text's
  ;; characters are units too: a typed space or line break at an edge moves out as well.
  ;; A unit's key: an old position, or (tkey i) for the typed text's character i.
  (define (tkey i) (- -1 i))
  (define (uch q) (if (< q 0) (string-ref typed (- -1 q)) (ch q)))
  (define ins (make-hasheqv))                ; position -> list of moved units' keys
  (define moved (make-hasheqv))              ; key of a moved unit -> #t
  (define typed-out (make-hasheqv))          ; index of a typed character moved out -> #t
  (define (blank? c) (or (char=? c #\space) (char=? c #\tab)))
  (define (typed-blank? c) (or (blank? c) (char=? c #\newline)))
  (define (size x) (- (md:inline-end x) (md:inline-start x)))
  (define edged
    (sort (filter (lambda (x) (and (or (md:emph? x) (md:strong? x) (md:strike? x))
                                   (not (hash-ref del (md:inline-start x) #f))))
                  nodes)
          < #:key size))
  (for ([x (in-list edged)])
    (define a (md:inline-start x)) (define b (md:inline-end x))
    (define-values (open close) (node-delimiters t x))
    (define cs (+ a (string-length open))) (define ce (- b (string-length close)))
    ;; what shows of the content, in order: (cons 'moved q) a unit moved to here, (cons 'typed i) a
    ;; typed character, (cons 'char p) a surviving visible character
    (define units
      (for*/list ([p (in-range cs (add1 ce))]
                  [u (in-list (append (map (lambda (q) (cons 'moved q)) (hash-ref ins p '()))
                                      (cond [(not (and typing? (= p at))) '()]
                                            [split? '((fixed . #f))]      ; the split text: never at an edge
                                            [else (for/list ([i (in-range (string-length typed))] #:unless (hash-ref typed-out i #f))
                                                    (cons 'typed i))])
                                      (if (and (< p ce) (not (hash-ref del p #f)) (not (span-at p)))
                                          (list (cons 'char p))
                                          '())))])
        (cons p u)))
    (define (blank-unit? pu)
      (define u (cdr pu))
      (case (car u)
        [(typed) (typed-blank? (string-ref typed (cdr u)))]
        [(moved) (if (< (cdr u) 0) (typed-blank? (uch (cdr u))) (blank? (uch (cdr u))))]
        [(fixed) #f]
        [else (blank? (ch (cdr u)))]))
    (define (take-blanks l) (let loop ([l l] [acc '()]) (if (and (pair? l) (blank-unit? (car l))) (loop (cdr l) (cons (car l) acc)) (reverse acc))))
    (define (unmove! pu)                       ; take a unit out of where it is now: its key
      (define u (cdr pu))
      (case (car u)
        [(moved) (hash-set! ins (car pu) (remv (cdr u) (hash-ref ins (car pu) '()))) (cdr u)]
        [(typed) (hash-set! typed-out (cdr u) #t) (tkey (cdr u))]
        [else (hash-set! del (cdr u) #t) (cdr u)]))
    (cond
      [(null? units) (void)]
      [(andmap blank-unit? units)
       ;; only spaces left: the delimiters go, the spaces stay where they show
       (del! a cs) (del! ce b)]
      [else
       (define lead (take-blanks units))
       (define trail (take-blanks (reverse units)))
       (unless (null? lead)
         (define qs (map unmove! lead))
         (for ([q (in-list qs)]) (hash-set! moved q #t))
         (hash-set! ins a (append (hash-ref ins a '()) qs)))
       (unless (null? trail)
         (define qs (reverse (map unmove! trail)))
         (for ([q (in-list qs)]) (hash-set! moved q #t))
         (hash-set! ins b (append qs (hash-ref ins b '()))))]))
  (define extra (make-hasheqv))              ; position -> a string put before it (an escape's `\`)
  (define (escape! p) (hash-set! extra p (string-append (hash-ref extra p "") "\\")))
  (define rep (make-hasheqv))                ; position -> the string that replaces it
  ;; a span's `_` delimiters made `*` (below): a literal `*` in what was read is escaped then, so the
  ;; new `*` cannot pair with it (`2*3*c*`). One that shows (no hidden span), is not escaped, not in code.
  (define escaped-stars? #f)
  (define (to-stars! x)
    (define-values (o c) (node-delimiters t x))
    (define a (md:inline-start x)) (define b (md:inline-end x))
    (for ([p (in-range a (+ a (string-length o)))] #:unless (hash-ref del p #f)) (hash-set! del p #t) (hash-set! rep p "*"))
    (for ([p (in-range (- b (string-length c)) b)] #:unless (hash-ref del p #f)) (hash-set! del p #t) (hash-set! rep p "*"))
    (unless escaped-stars?
      (set! escaped-stars? #t)
      ;; in the whole paragraph (a star lines above can pair too), but only in its own text: never code,
      ;; an autolink, a wiki link's target or HTML. In a text node a `*` is literal: escaped already
      ;; when an odd run of backslashes is before it.
      (define (escaped? p) (odd? (let loop ([q (sub1 p)] [k 0]) (if (and (>= q 0) (char=? (ch q) #\\)) (loop (sub1 q) (add1 k)) k))))
      (for* ([r (in-list (paragraph-text doc a #f #f))]
             [p (in-range (car r) (min len (cdr r)))]
             #:when (and (char=? (ch p) #\*) (not (hash-ref del p #f)) (not (escaped? p))))
        (escape! p))))
  (define (underscores? x) (let-values ([(o c) (node-delimiters t x)]) (regexp-match? #rx"^_+$" o)))
  ;; what goes where the text was typed. A paragraph break in it, inside a span, closes the span
  ;; before the break and opens it again after (`**bQ**\n\n**Rd**`); a span with nothing that shows on
  ;; one side of the break takes its delimiter across instead, so no span is left empty.
  (define typed-text
    (cond
      [(not typing?) ""]
      [(not split?) (list->string (for/list ([c (in-string typed)] [i (in-naturals)] #:unless (hash-ref typed-out i #f)) c))]
      [else
       ;; the stretch that leaves the span: from the first paragraph break or fence line (with the
       ;; line break before it) to the last (with the line break after it)
       (define n (string-length typed))
       (define (nl? i) (and (<= 0 i) (< i n) (char=? (string-ref typed i) #\newline)))
       (define breaks
         (append (for/list ([m (in-list (regexp-match-positions* #px"\n[ \t]*(?=\n)" typed))])
                   (cons (car m) (cdr m)))
                 (for/list ([m (in-list (regexp-match-positions* fence-line-rx typed))])
                   (cons (if (nl? (sub1 (car m))) (sub1 (car m)) (car m))
                         (if (nl? (cdr m)) (cdr m) (sub1 (cdr m)))))))
       (define (non-blank-edge str from dir)   ; the paragraph break's edge, its spaces taken in
         (let loop ([i from]) (if (and (if (< dir 0) (> i 0) (< i (string-length str)))
                                       (typed-blank? (string-ref str (if (< dir 0) (sub1 i) i))))
                                  (loop (+ i dir)) i)))
       (define j0 (non-blank-edge typed (apply min (map car breaks)) -1))
       (define j1 (non-blank-edge typed (min n (add1 (apply max (map cdr breaks)))) 1))
       (define (kept-visible? lo hi) (for/or ([p (in-range lo hi)]) (and (not (hash-ref del p #f)) (not (span-at p)) (not (blank? (ch p))))))
       (define around (sort (filter (lambda (x) (and (< (md:inline-start x) at (md:inline-end x)) (not (hash-ref del (md:inline-start x) #f))))
                                    nodes)
                            < #:key size))
       ;; spaces at the typed text's ends, at a span's edge (nothing shows between them and its
       ;; delimiters), go outside the outermost such span, as visible-deletion moves any edge space
       (define (outermost-empty side) (for/last ([x (in-list around)]
                                                 #:unless (let-values ([(o c) (node-delimiters t x)])
                                                            (if (eq? side 'before)
                                                                (kept-visible? (+ (md:inline-start x) (string-length o)) at)
                                                                (kept-visible? at (- (md:inline-end x) (string-length c))))))
                                        x))
       (define head0 (substring typed 0 j0)) (define tail0 (substring typed j1))
       (define hlead (car (regexp-match #px"^[ \t]*" head0)))
       (define ttrail (car (regexp-match #px"[ \t]*$" tail0)))
       (define head
         (let ([x (and (positive? (string-length hlead)) (outermost-empty 'before))])
           (cond [x (hash-set! extra (md:inline-start x) (string-append (hash-ref extra (md:inline-start x) "") hlead))
                    (substring head0 (string-length hlead))]
                 [else head0])))
       (define tail
         (let ([x (and (positive? (string-length ttrail)) (outermost-empty 'after))])
           (cond [x (hash-set! extra (md:inline-end x) (string-append ttrail (hash-ref extra (md:inline-end x) "")))
                    (substring tail0 0 (- (string-length tail0) (string-length ttrail)))]
                 [else tail0])))
       ;; spaces of the old text next to the caret, on a side the typed text adds nothing to (it starts or
       ;; ends with the break), and a line break there: inside a span they would end its first half or start its second
       ;; (`**a **`, `** b**`, showing the stars). They go after the closing delimiters, before the break,
       ;; where they show nothing (not after the opening ones, where four would make code).
       ;; the kept blanks from the caret on, in direction dir, stepping over the deleted selection and
       ;; hidden markup (an inner span's delimiter) but not out of the outermost span's content: their
       ;; positions, in the text's order
       (define (old-blanks dir in0 in1)
         (let loop ([p at] [acc '()])
           (define q (if (< dir 0) (sub1 p) p))
           (cond [(not (and (<= in0 q) (< q in1) (< q len))) (if (< dir 0) acc (reverse acc))]
                 [(hash-ref del q #f) (loop (+ p dir) acc)]      ; the selection replaced: on past it
                 ;; a blank even when hidden: a hard break's spaces go with its line break
                 [(or (blank? (ch q)) (char=? (ch q) #\newline)) (loop (+ p dir) (cons q acc))]
                 [(span-at q) (loop (+ p dir) acc)]
                 [else (if (< dir 0) acc (reverse acc))])))
       (define edge-blanks
         (if (null? around)
             ""
             (let*-values ([(x) (last around)]
                           [(o c) (node-delimiters t x)]
                           [(in0 in1) (values (+ (md:inline-start x) (string-length o)) (- (md:inline-end x) (string-length c)))]
                           [(qs) (append (if (zero? (string-length head)) (old-blanks -1 in0 in1) '())
                                         (if (zero? (string-length tail)) (old-blanks 1 in0 in1) '()))])
               (for ([q (in-list qs)]) (hash-set! del q #t))
               (list->string (map ch qs)))))
       (define-values (closes opens)          ; innermost first
         (for/fold ([closes '()] [opens '()] #:result (values (reverse closes) (reverse opens))) ([x (in-list around)])
           (define a (md:inline-start x)) (define b (md:inline-end x))
           (define-values (o c) (node-delimiters t x))
           (define cs (+ a (string-length o))) (define ce (- b (string-length c)))
           (define before? (or (positive? (string-length head)) (kept-visible? cs at)))
           (define after? (or (positive? (string-length tail)) (kept-visible? at ce)))
           ;; a `_` span split takes `*`: one half may touch a letter, where `_` cannot close or open
           (define u? (underscores? x))
           (define (star str) (if u? (make-string (string-length str) #\*) str))
           (begin0
             (cond [(and before? after?) (values (cons (star c) closes) (cons (star o) opens))]
                   [before? (del! ce b) (values (cons (star c) closes) opens)]
                   [after? (del! a cs) (values closes (cons (star o) opens))]
                   [else (del! a cs) (del! ce b) (values closes opens)])
             (when u? (to-stars! x)))))
       (string-append head (apply string-append closes) edge-blanks (substring typed j0 j1)
                      (apply string-append (reverse opens)) tail)]))
  (define (typed-at p) (and typing? (= p at) (positive? (string-length typed-text)) typed-text))
  ;; two spans of a kind with the same delimiters that the edit leaves touching (`**a**` `**b**`, the
  ;; space between deleted) become one, as two bold runs that meet are one bold run: the first's
  ;; closing and the second's opening delimiters go (`**a****b**` would show its stars). Again for
  ;; the spans inside them, which then touch too (`***a***` `***b***`).
  (define joined (make-hasheq))              ; a span -> the span joined to its end
  (define (delimiters x) (call-with-values (lambda () (node-delimiters t x)) cons))
  (define (gone? p q)                        ; nothing of old [p, q) is left, nothing put there
    (and (for/and ([i (in-range p q)]) (hash-ref del i #f))
         (for/and ([i (in-range p (add1 q))]) (and (null? (hash-ref ins i '())) (not (typed-at i))))))
  ;; the spans of the lines read, not only those meeting the deletion: an inner span (`***a***`'s
  ;; `**a**`) ends before the deleted space
  (define joinable
    (filter (lambda (x) (and (or (md:emph? x) (md:strong? x) (md:strike? x)) (not (hash-ref del (md:inline-start x) #f))))
            (if (null? edged) '() wide)))   ; none meets the deletion: none can join
  (let loop ()
    (define pair
      (for*/first ([x (in-list joinable)] #:unless (or (hash-ref joined x #f) (hash-ref del (md:inline-start x) #f))
                   [y (in-list joinable)] #:unless (or (eq? x y) (hash-ref del (md:inline-start y) #f))
                   #:when (and (eq? (vector-ref (struct->vector x) 0) (vector-ref (struct->vector y) 0))
                               (<= (md:inline-end x) (md:inline-start y))
                               (gone? (md:inline-end x) (md:inline-start y))
                               (equal? (delimiters x) (delimiters y))))
        (cons x y)))
    (when pair
      (define x (car pair)) (define y (cdr pair))
      (define-values (xo xc) (node-delimiters t x))
      (define-values (yo yc) (node-delimiters t y))
      (del! (- (md:inline-end x) (string-length xc)) (md:inline-end x))
      (del! (md:inline-start y) (+ (md:inline-start y) (string-length yo)))
      (hash-set! joined x y)
      (loop)))
  (define (joined-end x) (let ([y (hash-ref joined x #f)]) (if y (joined-end y) x)))
  (define joined-into (for/hasheq ([(x y) (in-hash joined)]) (values y x)))
  ;; `_` cannot open after or close before a letter or digit (`_c_e` is not emphasis): a span with `_`
  ;; delimiters that the edit leaves touching one takes `*` instead, which can (to-stars!)
  (define (char-after p)                     ; the first character of the new text at or after old p
    (let loop ([p p])
      (cond [(pair? (hash-ref ins p '())) (uch (car (hash-ref ins p)))]
            [(typed-at p) => (lambda (s) (string-ref s 0))]
            [(>= p len) #f]
            [(hash-ref del p #f) (loop (add1 p))]
            [else (ch p)])))
  (define (char-before p)                    ; the last character of the new text before old p
    (let loop ([p p])
      (cond [(typed-at p) => (lambda (s) (string-ref s (sub1 (string-length s))))]
            [(pair? (hash-ref ins p '())) (uch (last (hash-ref ins p)))]
            [(<= p 0) #f]
            [(hash-ref del (sub1 p) #f) (loop (sub1 p))]
            [else (ch (sub1 p))])))
  (define (word-char? c) (and c (or (char-alphabetic? c) (char-numeric? c))))
  (for ([x (in-list edged)] #:unless (or (hash-ref del (md:inline-start x) #f) (hash-ref joined-into x #f)))
    (define z (joined-end x))
    (define a (md:inline-start x)) (define b (md:inline-end z))
    (when (and (underscores? x) (underscores? z)
               (or (word-char? (char-before a)) (word-char? (char-after b))))
      (to-stars! x)
      (unless (eq? z x) (to-stars! z))))
  ;; a line whose first characters are deleted never begins a block it did not (`Revenue - 2026` less
  ;; `Revenue ` is not a bullet; `x\tcode` less `x` is not code): what would begin one is escaped, as
  ;; pasted text is (escape-line), and an indent of four columns is made of no-break spaces
  (when (and (< at len) (not (typed-at at)))
    (define ls (text-line->offset t (text-offset->line t at)))
    (define pe (prefix-end s doc t ls))
    (when (and (>= at pe)
               (for/and ([p (in-range pe at)]) (or (hash-ref del p #f) (blank? (ch p))))   ; spaces may lead
               (not (regexp-match? #px"#[ \t]*$" (text-ref-string t ls pe)))    ; a heading's text is never a block
               (not (in-code? doc t pe)))
      ;; the new line from pe: (cons char key), key the old position, or #f for a character put there
      (define head
        (let loop ([p pe] [acc '()])
          (define put (append (for/list ([q (in-list (hash-ref ins p '()))]) (cons (uch q) #f))
                              (for/list ([c (in-string (or (typed-at p) ""))]) (cons c #f))
                              (for/list ([c (in-string (hash-ref rep p ""))]) (cons c #f))))
          (define acc* (append (reverse put) acc))
          (cond [(>= p len) (reverse acc*)]
                [(hash-ref del p #f) (loop (add1 p) acc*)]
                [(char=? (ch p) #\newline) (reverse acc*)]
                [else (loop (add1 p) (cons (cons (ch p) p) acc*))])))
      (define fix (line-start-fix (list->string (map car head))))
      (cond
        [(pair? fix) (let ([k (cdr (list-ref head (cdr fix)))]) (when k (escape! k)))]
        [(eq? fix 'indent)
         (for ([u (in-list head)] #:break (not (memv (car u) '(#\space #\tab))))
           (when (cdr u)
             (hash-set! del (cdr u) #t)
             (hash-set! rep (cdr u) (if (char=? (car u) #\tab) "\u00A0\u00A0\u00A0\u00A0" "\u00A0"))))])))
  ;; the edits: runs of deleted positions, with what is put at each position (moved units, then the
  ;; typed text, then an escape, then a replacing string) in the run that holds it
  (define where (make-hasheqv))              ; inserted thing (a moved unit's key, or 'typed) -> (cons edit-start offset)
  (define edits
    (let loop ([ps (sort (remove-duplicates (append (hash-keys del) (hash-keys ins) (hash-keys extra) (if typing? (list at) '()))) <)]
               [acc '()])
      (cond
        [(null? ps)
         (for/list ([e (in-list (reverse acc))]
                    #:unless (and (= (vector-ref e 0) (vector-ref e 1)) (zero? (file-position (vector-ref e 2)))))
           (list (vector-ref e 0) (vector-ref e 1) (get-output-string (vector-ref e 2))))]
        [else
         (define p (car ps))
         (define cur (if (and (pair? acc) (= (vector-ref (car acc) 1) p)) (car acc) (vector p p (open-output-string))))
         (define o (vector-ref cur 2))
         (for ([q (in-list (hash-ref ins p '()))])
           (hash-set! where q (cons (vector-ref cur 0) (file-position o)))
           (write-char (uch q) o))
         (when (and typing? (= p at))
           (hash-set! where 'typed (cons (vector-ref cur 0) (file-position o)))
           (write-string typed-text o))
         (write-string (hash-ref extra p "") o)
         (write-string (hash-ref rep p "") o)
         (when (hash-ref del p #f) (vector-set! cur 1 (add1 p)))
         (loop (cdr ps) (if (eq? cur (and (pair? acc) (car acc))) acc (cons cur acc)))])))
  ;; the new position of an edit's start
  (define (start-in-new e0)
    (for/fold ([q e0]) ([e (in-list edits)] #:when (< (car e) e0))
      (+ q (- (string-length (caddr e)) (- (cadr e) (car e))))))
  (define (new-of thing) (let ([w (hash-ref where thing)]) (+ (start-in-new (car w)) (cdr w))))
  ;; the caret: after typed text; next to a moved space, on the same side of it; else mapped through
  (define (neighbour p dir)                   ; the nearest visible old character, moved or kept
    (let loop ([q (if (> dir 0) p (sub1 p))])
      (cond [(or (< q 0) (>= q len)) #f]
            [(hash-ref moved q #f) (cons 'moved q)]
            [(and (not (hash-ref del q #f)) (not (span-at q))) (cons 'kept q)]
            [(char=? (ch q) #\newline) #f]
            [else (loop (+ q dir))])))
  (define caret
    (cond
      [typing?
       (define last-i (sub1 (string-length typed)))
       (if (hash-ref typed-out last-i #f)
           (add1 (new-of (tkey last-i)))
           (+ (new-of 'typed) (string-length typed-text)))]
      [(let ([l (neighbour caret0 -1)]) (and l (eq? (car l) 'moved) l)) => (lambda (l) (add1 (new-of (cdr l))))]
      [(let ([r (neighbour caret0 1)]) (and r (eq? (car r) 'moved) r)) => (lambda (r) (new-of (cdr r)))]
      [else (map-through edits caret0)]))
  (values edits caret))

;; Where position p goes after edits (sorted (list a b str)).
(define (map-through edits p)
  (for/fold ([q p]) ([e (in-list (reverse edits))])
    (define a (car e)) (define b (cadr e)) (define n (string-length (caddr e)))
    (cond [(<= b p) (+ q (- n (- b a)))]
          [(< a p) (- q (- p a))]
          [else q])))

;; The positions a deletion of [from, to) keeps in a fenced code block it holds only part of: the
;; fence lines and the line breaks before and after each.
(define (fence-keep doc t from to)
  (define len (text-length t))
  (define (newline-at? p) (and (<= 0 p) (< p len) (char=? (text-char-ref t p) #\newline)))
  (append*
   (for/list ([cb (in-list (fenced-blocks doc from to))])
     (define bs (text-line->offset t (text-offset->line t (md:block-start cb))))
     (define be (md:block-end cb))
     (cond
       [(and (<= from bs) (>= to be)) '()]                 ; all of it: it goes as a whole
       [else
        (define-values (o oe c cs) (fence-lines t cb))
        (append (if (newline-at? (sub1 bs)) (list (sub1 bs)) '())
                (range bs (min len (add1 oe)))
                (if (< cs be) (range (max 0 (sub1 cs)) be) '())
                (if (newline-at? be) (list be) '()))]))))
;; Typed text that leaves a span it goes into: a paragraph break, or a code fence line.
(define fence-line-rx #px"(?m:^[ \t]*(?:```|~~~)[^\n]*)")
(define split-rx #px"\n[ \t]*\n|(?m:^[ \t]*(?:```|~~~))")

;; The plain text of the paragraph or heading holding p, over [from, to] (all of it when from is #f): a
;; list of (cons from to), its text nodes, also inside emphasis and a link's text, never code, an
;; autolink, a wiki link or HTML.
(define (paragraph-text doc p from to)
  (define blk
    (let walk ([b doc])
      (and (<= (md:block-start b) p) (<= p (md:block-end b))
           (cond [(or (md:paragraph? b) (md:heading? b)) b]
                 [(md:document? b) (ormap walk (top-blocks-meeting b p p))]
                 [(md:block-quote? b) (ormap walk (md:block-quote-children b))]
                 [(md:list-block? b) (ormap walk (md:list-block-children b))]
                 [(md:list-item? b) (ormap walk (md:list-item-children b))]
                 [else #f]))))
  (if blk
      (let collect ([xs (if from (inlines-meeting blk from to) (md:block-inlines blk))])
        (append*
         (for/list ([x (in-list xs)])
           (cond [(md:text? x) (list (cons (md:inline-start x) (md:inline-end x)))]
                 [(md:emph? x) (collect (md:emph-children x))]
                 [(md:strong? x) (collect (md:strong-children x))]
                 [(md:strike? x) (collect (md:strike-children x))]
                 [(and (md:link? x) (not (memq (md:link-kind x) '(literal autolink)))) (collect (md:link-children x))]
                 [else '()]))))
      '()))

;; The fenced code blocks meeting [from, to].
(define (fenced-blocks doc from to)
  (let walk ([b doc])
    (cond
      [(not (and (<= (md:block-start b) to) (>= (md:block-end b) from))) '()]
      [(md:code-block? b) (if (md:code-block-fenced? b) (list b) '())]
      [(md:document? b) (append-map walk (top-blocks-meeting b from to))]
      [(md:block-quote? b) (append-map walk (md:block-quote-children b))]
      [(md:list-block? b) (append-map walk (md:list-block-children b))]
      [(md:list-item? b) (append-map walk (md:list-item-children b))]
      [else '()])))

;; ---- the planner -----------------------------------------------------------------------------------

(define (md-plan s op from to str)
  (define doc (formatted-doc s))
  (and doc
       (case op
         [(range) (let-values ([(es caret) (visible-deletion s doc from to from)])
                    ;; nothing visible selected (only hidden markup, which no drag or Shift-arrow
                    ;; makes): #f, so the view deletes exactly what was asked (a program's range)
                    (and (pair? es) (cons es caret)))]
         [(backward) (plan-backward s doc from)]
         [(forward) (plan-forward s doc from)]
         [(insert) (plan-insert s doc from to str)]
         [else #f])))

(define (plan-backward s doc c)
  (define t (editor-state-text s))
  (define ln (text-offset->line t c))
  (define ls (text-line->offset t ln))
  (define pe (prefix-end s doc t ls))
  (cond
    ;; just after a line's prefix: its innermost piece goes
    [(and (> pe ls) (<= c pe) (line-start? s c))
     (define pieces (prefix-pieces s doc t ls))
     (define last-piece (and (pair? pieces) (last pieces)))
     (and last-piece
          (let ([es (list (list (car last-piece) (cdr last-piece) ""))])
            (cons es (car last-piece))))]
    ;; at a line's start, after a skip line: a rule goes; into a code block or a heading, a move
    [(and (= c ls) (> ls 0) (state-skip-line? s (sub1 ls)))
     (define pls (text-line->offset t (sub1 ln)))
     (define h (hidden-at s pls))
     (cond
       [(and h (rule-line? s doc pls))
        (cons (list (list pls ls "")) pls)]
       [else (cons '() (caret-stop s (sub1 ls) -1))])]
    [else
     (define q (visible-before s c))
     (and (>= q 0)
          (let*-values ([(a b) (unit-around s q)]
                        [(es caret) (visible-deletion s doc a b a)])
            (and (pair? es) (cons es caret))))]))
;; The unit a character belongs to for Backspace and Delete: a checkbox (a replace) whole, else
;; the character. (values from to)
(define (unit-around s q)
  (define r (for*/first ([pr (in-list (state-decorations s))]
                         [d (in-list (decorations-in (cdr pr) q (add1 q)))]
                         #:when (and (eq? (decoration-kind d) 'replace) (<= (decoration-from d) q) (< q (decoration-to d))))
              d))
  (cond
    [r
     ;; a checkbox goes with the hidden space after it
     (define e (decoration-to r))
     (define t (editor-state-text s))
     (values (decoration-from r)
             (if (and (< e (text-length t)) (char=? (text-char-ref t e) #\space) (hidden-at s e)) (add1 e) e))]
    [else (values q (add1 q))]))

(define (plan-forward s doc c)
  (define t (editor-state-text s))
  (define len (text-length t))
  (define q (visible-after s c))
  (cond
    [(>= q len) (cons '() c)]
    ;; at a line's end, before a skip line
    [(and (char=? (text-char-ref t q) #\newline) (< (add1 q) len) (state-skip-line? s (add1 q)))
     (define nls (add1 q))
     (cond
       [(rule-line? s doc nls)
        (define nle (text-line-end t (text-offset->line t nls)))
        (cons (list (list q nle "")) c)]
       [else (cons '() (caret-stop s nls 1))])]
    [else
     (define-values (a b) (unit-around s q))
     (define-values (es caret) (visible-deletion s doc a b c))
     (and (pair? es) (cons es caret))]))

;; Whether the skip line starting at ls is a thematic break's (drawn as a rule).
(define (rule-line? s doc ls)
  (define t (editor-state-text s))
  (for/or ([v (in-list (line-spans doc t ls))]) (eq? (vector-ref v 2) 'rule)))

;; Typing str at the caret (from = to), or over a selection (the visible deletion, then str where
;; the selection started): a space or a line break at a styled word's edge goes outside its
;; delimiters, before the opening or after the closing ones, as visible-deletion moves it. One
;; ordinary character typed is the view's own insert (#f): the planner is not on that path.
(define (plan-insert s doc from to str)
  (cond
    [(and (= from to) (or (zero? (string-length str))
                          (and (= (string-length str) 1) (not (char-whitespace? (string-ref str 0))))))
     #f]
    ;; at a caret with no hidden markup next to it, nothing to split: the view's own insert (a space or
    ;; Enter in plain text costs the same in a note of any length)
    [(and (= from to) (not (regexp-match? split-rx str)) (not (hidden-near? s from))) #f]
    [else
     (define-values (es caret) (visible-deletion s doc from to from #:typed str))
     (cons es caret)]))

;; Whether hidden text touches p (a span's delimiters, an escape, a line's prefix): the caret may be at
;; a styled word's edge. One decoration lookup, not a walk of the note.
(define (hidden-near? s p)
  (define-values (a b) (hidden-cluster s p))
  (and a #t))

;; ---- what shows: Find and Copy ------------------------------------------------------------------

;; The text of [from, to) as Formatted shows it, without its hidden markup: (cons string index), where
;; index is a vector of the source position of each shown character, and one more entry, to. #f in
;; Source or outside Markdown. Find searches it (ui/find-bar.rkt) and maps matches back.
(define (md-visible-text s [from 0] [to (text-length (editor-state-text s))])
  (define doc (formatted-doc s))
  (and doc
       (let* ([t (editor-state-text s)]
              [src (text-ref-string t from to)]
              [spans (near-hidden-spans doc from to)]
              [o (open-output-string)])
         (define idx
           (let loop ([p from] [sp spans] [acc '()])
             (cond
               [(>= p to) (reverse (cons to acc))]
               [(and (pair? sp) (>= p (vector-ref (car sp) 1))) (loop p (cdr sp) acc)]
               [(and (pair? sp) (>= p (vector-ref (car sp) 0))
                     (not (char=? (string-ref src (- p from)) #\newline)))
                (loop (add1 p) sp acc)]
               [else (write-char (string-ref src (- p from)) o) (loop (add1 p) sp (cons p acc))])))
         (cons (get-output-string o) (list->vector idx)))))

;; A styled node's own delimiters: (values open close), the source text before its content and after.
;; t: a text, or a string (a fragment parsed on its own).
(define (node-delimiters t x)
  (define a (md:inline-start x)) (define b (md:inline-end x))
  (define src (if (string? t) (substring t a b) (text-ref-string t a b)))
  (define kids (cond [(md:emph? x) (md:emph-children x)] [(md:strong? x) (md:strong-children x)]
                     [(md:strike? x) (md:strike-children x)] [(md:link? x) (md:link-children x)]
                     [(md:image? x) (md:image-children x)] [else #f]))
  (cond
    [(pair? kids)
     (values (substring src 0 (- (md:inline-start (car kids)) a))
             (substring src (- (md:inline-end (last kids)) a)))]
    [(md:code-span? x)
     (values (car (regexp-match #px"^`+ ?" src)) (car (regexp-match #px" ?`+$" src)))]
    [(md:wiki-link? x)
     (values (car (regexp-match #px"^\\[\\[(?:[^|\\]]*\\|)?" src)) "]]")]
    [else (values "" "")]))

;; The code block (fenced or indented) whose lines hold p, or #f.
(define (code-block-at doc p)
  (let walk ([b doc])
    (and (<= (md:block-start b) p) (< p (md:block-end b))
         (cond
           [(md:code-block? b) b]
           [(md:document? b) (ormap walk (top-blocks-meeting b p p))]
           [(md:block-quote? b) (ormap walk (md:block-quote-children b))]
           [(md:list-block? b) (ormap walk (md:list-block-children b))]
           [(md:list-item? b) (ormap walk (md:list-item-children b))]
           [else #f]))))
;; A fenced code block's fence lines: (values open open-end close close-start), open the opening
;; line's fence and info (```` ```py ````), open-end the end of that line, close the fence that closes
;; it, close-start the start of its closing line (the block's end when it has none).
(define (fence-lines t cb)
  (define a (md:block-start cb))
  (define line-a (text-offset->line t a))
  (define oe (text-line-end t line-a))
  (define m (regexp-match #px"(`{3,}|~{3,})[^\n]*" (text-ref-string t a oe)))
  (define last-line (text-offset->line t (max a (sub1 (md:block-end cb)))))
  (define ls (text-line->offset t last-line))
  (define closed? (and (> last-line line-a)
                       (regexp-match? (pregexp (string-append "^[ \t>]*" (regexp-quote (cadr m))))
                                      (text-ref-string t ls (text-line-end t last-line)))))
  (values (string-trim-right (car m)) oe (cadr m) (if closed? ls (md:block-end cb))))
(define (string-trim-right str) (regexp-replace #px"\\s+$" str ""))
(define (ends-in-newline? str) (and (positive? (string-length str)) (char=? (string-ref str (sub1 (string-length str))) #\newline)))

;; Copy in Formatted: (cons plain markdown) for [from, to), or #f in Source. plain is what shows (the
;; system clipboard gets it: a mail or a Word document receives the words, not the markup); markdown
;; is the fragment as balanced Markdown, or #f when it is plain text (a piece of one code line):
;;   - the spans cut by the selection closed again (`**bo` -> `**bo**`);
;;   - for a selection of several lines, the first line's prefix (its `- ` or `> `) too;
;;   - a code fence cut by the selection opened or closed again; several lines inside one code block
;;     are a code block.
(define (md-copy-text s from to)
  (define doc (formatted-doc s))
  (and doc (< from to)
       (let* ([t (editor-state-text s)]
              [ls (text-line->offset t (text-offset->line t from))]
              [multi? (> (text-offset->line t to) (text-offset->line t from))]
              [from* (if (and multi? (= from (prefix-end s doc t ls))) ls from)]
              [nodes (styled-inlines doc from* to)]
              [opens (sort (filter (lambda (x) (< (md:inline-start x) from* (md:inline-end x))) nodes)
                           (lambda (x y) (or (< (md:inline-start x) (md:inline-start y))
                                             (and (= (md:inline-start x) (md:inline-start y)) (> (md:inline-end x) (md:inline-end y))))))]
              [closes (sort (filter (lambda (x) (< (md:inline-start x) to (md:inline-end x))) nodes)
                            (lambda (x y) (< (md:inline-end x) (md:inline-end y))))])
         (define (fenced x) (and x (md:code-block-fenced? x) x))
         (define cb-from (fenced (code-block-at doc from*)))
         (define cb-to (fenced (code-block-at doc (sub1 to))))
         ;; a fence to open again: the start is past the opening line; to close: the end is before the closing line
         (define reopen (and cb-from (let-values ([(o oe c cs) (fence-lines t cb-from)]) (and (> from* oe) o))))
         (define reclose (and cb-to (let-values ([(o oe c cs) (fence-lines t cb-to)]) (and (<= to cs) c))))
         (define body (text-ref-string t from* to))
         (define md
           (cond
             [(and reopen reclose (eq? cb-from cb-to) (not multi?)) #f]   ; a piece of one code line
             [else
              (string-append
               (if reopen (string-append reopen "\n") "")
               (apply string-append (for/list ([x (in-list opens)]) (let-values ([(o c) (node-delimiters t x)]) o)))
               body
               (apply string-append (for/list ([x (in-list closes)]) (let-values ([(o c) (node-delimiters t x)]) c)))
               (if reclose (string-append (if (ends-in-newline? body) "" "\n") reclose) ""))]))
         (cons (car (md-visible-text s from to)) md))))

;; ---- Copy and Paste ---------------------------------------------------------------------------------
;; Text pasted from another app appears exactly as pasted (decided 2026-12-18, as Word's Paste keeps
;; text as text): its Markdown-active characters are escaped, so `*`, `_`, `#` and a line's `- ` or `1.`
;; never turn into formatting. Only Rackmac's own copy, while the clipboard still holds it, comes with
;; its Markdown: a Formatted copy's balanced fragment, or a Markdown note's Source text.

;; The last copy from a Markdown note: (vector plain markdown owner prefix?), or #f. markdown is #f for plain
;; text; owner is view-clipboard-owner's value once the copy is on the clipboard.
(define last-copy #f)
(define (markdown-state? s)
  (and (state-has-structure? s) (eq? (structure-provider-name (structure-provider (state-structure s))) 'markdown)))
(define (md-copy-filter s from to)
  (define c (md-copy-text s from to))
  ;; prefix?: the Markdown begins with its first line's block prefix (a copy of several lines from a
  ;; line's text start, or a Source copy from a line's start), which fit-block may drop
  (define t (editor-state-text s))
  (define ls (text-line->offset t (text-offset->line t from)))
  (set! last-copy
        (cond [c (define doc (formatted-doc s))
                 (vector (car c) (cdr c) #f
                         (and (cdr c) (> (text-offset->line t to) (text-offset->line t from))
                              (let ([pe (prefix-end s doc t ls)]) (and (> pe ls) (= from pe)))))]
              [(and (markdown-state? s) (< from to))   ; Source: the clipboard gets the Markdown itself
               (define raw (text-ref-string t from to))
               (vector raw raw #f (= from ls))]
              [else #f]))
  (and c (car c)))
(define (md-copied!)
  (when last-copy (vector-set! last-copy 2 ((view-clipboard-owner)))))
;; The Markdown of Rackmac's own copy, when the clipboard still holds it as str; else #f.
(define (own-markdown str)
  (and last-copy (string=? str (vector-ref last-copy 0))
       (let ([o (vector-ref last-copy 2)]) (and o (eq? o ((view-clipboard-owner)))))
       (vector-ref last-copy 1)))

(define (md-paste-text s str0)
  (define str (regexp-replace* #rx"\r\n?" str0 "\n"))
  (define doc (and (markdown-state? s) (formatted-doc s)))
  (cond
    [(not (markdown-state? s)) str0]
    [(not doc) (or (own-markdown str) str0)]                  ; Source shows the Markdown: as is
    [else
     (define m (selection-main (editor-state-selection s)))
     (define from (sel-range-from m)) (define to (sel-range-to m))
     ;; where the text goes: the first visible character of a selection, as typing over one
     (define p (if (< from to) (let ([q (visible-after s from)]) (if (< q to) q from)) from))
     (cond
       [(in-code? doc (editor-state-text s) p) str]                                 ; into code: the characters themselves
       [(own-markdown str) => (lambda (md) (fit-block s doc p (fit-markdown doc p md) (vector-ref last-copy 3)))]
       [else (escape-pasted str (text-start? s doc p))])]))

;; Whether p starts its line's text: after the line's hidden prefix and any spaces that show.
(define (text-start? s doc p)
  (define t (editor-state-text s))
  (define ls (text-line->offset t (text-offset->line t p)))
  (define pe (prefix-end s doc t ls))
  (or (line-start? s p) (and (>= p pe) (regexp-match? #px"^[ \t]*$" (text-ref-string t pe p)))))

;; Rackmac's own Markdown pasted inside a line: its first line joins the line, so the block prefix it
;; carries (`# `, `> `) goes, as Word's first pasted paragraph takes the paragraph it goes into; a code
;; fence it begins or ends with goes on a line of its own (`pa```` would show its backticks).
(define (fit-block s doc p md prefix?)
  (define t (editor-state-text s))
  (define ln (text-offset->line t p))
  (define before? (> p (text-line->offset t ln)))
  (define after? (< p (text-line-end t ln)))
  (define lines (regexp-split #rx"\n" md))
  (define (fence? l) (regexp-match? #px"^[ \t]*(?:```|~~~)" l))
  (string-append
   (if (and before? (fence? (car lines))) "\n" "")
   (if (and before? prefix? (not (fence? (car lines)))) (regexp-replace block-prefix-rx md "") md)
   (if (and after? (pair? (cdr lines)) (fence? (last lines))) "\n" "")))
(define block-prefix-rx
  #px"^(?:[ \t]{0,3}(?:>[ \t]?|[-+*][ \t]+|[0-9]{1,9}[.)][ \t]+)(?:\\[[ xX]\\][ \t]+)?)*(?:[ \t]{0,3}#{1,6}[ \t]+)?")

;; Whether p is inside code: a code block's lines or a code span. At the text's very end p is after
;; every block, so there it is code when it ends a fence that is never closed, or an indented block's
;; last line (not the empty line after one).
(define (in-code? doc t p)
  (define len (text-length t))
  (or (and (code-block-at doc p) #t)
      (and (= p len) (> p 0)
           (let ([cb (or (code-block-at doc (sub1 p))     ; a block ends before its own line break
                         (and (> p 1) (char=? (text-char-ref t (sub1 p)) #\newline) (code-block-at doc (- p 2))))])
             (and cb
                  (if (md:code-block-fenced? cb)
                      (let-values ([(o oe c cs) (fence-lines t cb)]) (= cs (md:block-end cb)))   ; never closed
                      (not (char=? (text-char-ref t (sub1 p)) #\newline))))))
      (for/or ([x (in-list (styled-inlines doc p p))])
        (and (md:code-span? x) (< (md:inline-start x) p (md:inline-end x))))))

;; Rackmac's own Markdown pasted at p: the delimiters of a span of a kind p is already inside are
;; dropped (`**bc**` pasted into a bold word stays one bold word, not `**a**bc**d**`; a link pasted
;; into a link keeps its text only).
(define (fit-markdown doc p md)
  (define kinds
    (for/list ([x (in-list (styled-inlines doc p p))]
               #:when (and (< (md:inline-start x) p (md:inline-end x)) (span-kind x)))
      (span-kind x)))
  (cond
    [(null? kinds) md]
    [else
     (define frag (md:parse-document md #:extensions md:all-extensions))
     (define cut (make-hasheqv))
     (for ([x (in-list (styled-inlines frag 0 (string-length md)))] #:when (memq (span-kind x) kinds))
       (define-values (o c) (node-delimiters md x))
       (for ([i (in-range (md:inline-start x) (+ (md:inline-start x) (string-length o)))]) (hash-set! cut i #t))
       (for ([i (in-range (- (md:inline-end x) (string-length c)) (md:inline-end x))]) (hash-set! cut i #t)))
     (list->string (for/list ([ch (in-string md)] [i (in-naturals)] #:unless (hash-ref cut i #f)) ch))]))
(define (span-kind x)
  (cond [(md:strong? x) 'strong] [(md:emph? x) 'emph] [(md:strike? x) 'strike]
        [(or (md:link? x) (md:wiki-link? x)) 'link] [else #f]))

;; Text from elsewhere, escaped so it shows as it is: every Markdown-active character inline, and at
;; a line's start (the first line's only when it goes at one) what would begin a block. An indent of
;; four columns, which would make a code block, becomes no-break spaces.
(define (escape-pasted str first-at-line-start?)
  (define lines (regexp-split #rx"\n" str))
  (apply string-append
         (add-between (for/list ([l (in-list lines)] [i (in-naturals)])
                        (escape-line l (or (> i 0) first-at-line-start?)))
                      "\n")))
(define (escape-line l line-start?)
  (define fix (and line-start? (line-start-fix l)))
  (cond
    [(eq? fix 'indent)
     (define lead (car (regexp-match #px"^[ \t]*" l)))
     (string-append (apply string-append (for/list ([c (in-string lead)]) (if (char=? c #\tab) "\u00A0\u00A0\u00A0\u00A0" "\u00A0")))
                    (escape-inline (substring l (string-length lead))))]
    [(pair? fix)
     (define i (cdr fix))
     (string-append (escape-inline (substring l 0 i))
                    (if (regexp-match? inline-active (string (string-ref l i))) "" "\\")   ; else escaped inline
                    (escape-inline (substring l i)))]
    [else (escape-inline l)]))

;; What would make str, at a line's start, begin a block: (cons 'escape i), a `\` to put before its
;; character i (a quote's `>`, a bullet, a heading's `#`, a numbered item's `.`, a rule, an underline, a
;; fence); 'indent, an indent of four columns, which would make a code block; or #f.
(define (line-start-fix str)
  (define lead (car (regexp-match #px"^[ \t]*" str)))
  (define n (string-length lead))
  (define body (substring str n))
  (define cols (for/fold ([c 0]) ([ch (in-string lead)]) (if (char=? ch #\tab) (* 4 (add1 (quotient c 4))) (add1 c))))
  (cond
    [(string=? body "") #f]
    [(>= cols 4) 'indent]
    [(regexp-match? #px"^(?:>|[-+*](?:[ \t]|$)|#{1,6}(?:[ \t]|$)|=+[ \t]*$|-+[ \t]*$|(?:[-*_][ \t]*){3,}$|`{3,}|~{3,})" body)
     (cons 'escape n)]
    [(regexp-match #px"^[0-9]{1,9}(?=[.)](?:[ \t]|$))" body) => (lambda (m) (cons 'escape (+ n (string-length (car m)))))]
    [else #f]))

;; Every Markdown-active character escaped, but in a web address (`https://x.y/a_b#sec`, `www.x.y`),
;; which stays as it is so it is still recognized as one (decided 2026-12-18): exactly the stretch the
;; parser makes a link of (`https://x.y/a*b*c` links to `…/a`, so `*b*` is escaped).
(define inline-active #px"[\\\\*_`~\\[\\]<|#]")
(define url-rx #px"https?://|www\\.")
(define (escape-inline str)
  (define (escape-chars str)
    (regexp-replace* #px"&(?=#?[A-Za-z0-9]+;)"
                     (regexp-replace* inline-active str (lambda (m) (string-append "\\" m)))
                     "\\\\&"))
  (define links
    (if (regexp-match? url-rx str)
        (sort (for/list ([x (in-list (styled-inlines (md:parse-document str #:extensions md:all-extensions) 0 (string-length str)))]
                         #:when (and (md:link? x) (eq? (md:link-kind x) 'literal)))
                (cons (md:inline-start x) (md:inline-end x)))
              < #:key car)
        '()))
  (let loop ([i 0] [ls links] [acc '()])
    (if (pair? ls)
        (loop (cdar ls) (cdr ls) (list* (substring str (caar ls) (cdar ls)) (escape-chars (substring str i (caar ls))) acc))
        (apply string-append (reverse (cons (escape-chars (substring str i)) acc))))))

(register-edit-planner! 'markdown 'markdown md-plan)
(register-clipboard-filter! 'markdown 'markdown #:copy md-copy-filter #:paste md-paste-text #:copied md-copied!)
