#lang racket/base
;; Editing a Markdown note in the Formatted view, whose markup is hidden (md-engine-styles.rkt's
;; hidden-spans): the view's delete planner (view.rkt's set-view-delete-planner!), so Backspace,
;; Delete, deleting a selection (Cut too, text-engine/document.rkt) and typing over one leave valid
;; Markdown, as a word processor leaves its formatting whole. The rules (UI-DESIGN §2.2.1):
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
         "../text-lib.rkt" "view-kinds.rkt" "caret-stops.rkt"
         (only-in "view.rkt" set-view-delete-planner! set-view-clipboard-filters!)
         (only-in "structure.rkt" state-has-structure? state-structure structure-provider structure-root
                  markdown-structure-provider)
         (only-in "md-engine-styles.rkt" state-source-view? hidden-spans)
         (prefix-in md: "../markdown-lib.rkt"))
(provide md-plan md-visible-deletion md-visible-text md-copy-text md-paste-text)

(define (formatted-doc s)
  (and (state-has-structure? s)
       (not (state-source-view? s))
       (let ([st (state-structure s)])
         (and (eq? (structure-provider st) markdown-structure-provider) (structure-root st)))))

;; ---- the spans the parse gives --------------------------------------------------------------------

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
        [(or (md:paragraph? b) (md:heading? b)) (for-each walk-inline (md:block-inlines b))]
        [(md:document? b) (for-each walk-block (md:document-children b))]
        [(md:block-quote? b) (for-each walk-block (md:block-quote-children b))]
        [(md:list-block? b) (for-each walk-block (md:list-block-children b))]
        [(md:list-item? b) (for-each walk-block (md:list-item-children b))]
        [else (void)])))
  (walk-block doc)
  acc)

;; The hidden spans of the line holding p, from hidden-spans: (vector from to kind size).
(define (line-spans doc t p)
  (define ln (text-offset->line t p))
  (hidden-spans doc (text-line->offset t ln) (text-line-end t ln)))

;; The end of the line's block prefix: its hidden 'prefix spans and checkboxes from the line's start,
;; as far as they meet. ls when it has none.
(define (prefix-end s doc t ls)
  (define spans (line-spans doc t ls))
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
;; list of (list a b ""), merged.
(define (md-visible-deletion s doc from to #:keep-spans? [keep-spans? #f])
  (define t (editor-state-text s))
  (define len (text-length t))
  (define del (make-hasheqv))                ; position -> #t
  (define (del! a b) (for ([i (in-range (max 0 a) (min len b))]) (hash-set! del i #t)))
  (define (ch p) (text-char-ref t p))
  (define nodes (styled-inlines doc from to))
  ;; what is hidden there, read once from the parse (not a decoration lookup per character)
  (define lo (text-line->offset t (text-offset->line t (apply min from (map md:inline-start nodes)))))
  (define hi (text-line-end t (text-offset->line t (min len (apply max to (map md:inline-end nodes))))))
  (define spans (list->vector (hidden-spans doc lo hi)))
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
  ;; a deleted line break takes the next line's prefix (the lines join); a line deleted from its
  ;; start through its break takes its own
  (for ([p (in-range from (min to len))] #:when (and (char=? (ch p) #\newline) (hash-ref del p #f)))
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
  ;; a span whose visible characters are all deleted goes whole, its delimiters too (one pass: an
  ;; inner span's visible characters are its outer span's, so no deletion here changes another's test)
  (for ([x (in-list nodes)] #:unless keep-spans?)
    (define a (md:inline-start x)) (define b (md:inline-end x))
    (define visible (for/list ([p (in-range a b)] #:unless (span-at p)) p))
    (when (and (pair? visible) (andmap (lambda (p) (hash-ref del p #f)) visible))
      (del! a b)))
  (define ps (sort (hash-keys del) <))
  (reverse
   (for/fold ([acc '()]) ([p (in-list ps)])
     (if (and (pair? acc) (= (cadr (car acc)) p))
         (cons (list (car (car acc)) (add1 p) "") (cdr acc))
         (cons (list p (add1 p) "") acc)))))

;; Where position p goes after edits (sorted (list a b str)).
(define (map-through edits p)
  (for/fold ([q p]) ([e (in-list (reverse edits))])
    (define a (car e)) (define b (cadr e)) (define n (string-length (caddr e)))
    (cond [(<= b p) (+ q (- n (- b a)))]
          [(< a p) (- q (- p a))]
          [else q])))

;; ---- the planner -----------------------------------------------------------------------------------

(define (md-plan s op from to str)
  (define doc (formatted-doc s))
  (and doc
       (case op
         [(range) (let ([es (md-visible-deletion s doc from to)])
                    (and (pair? es) (cons es (map-through es from))))]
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
          (let-values ([(a b) (unit-around s q)])
            (define es (md-visible-deletion s doc a b))
            (and (pair? es) (cons es (map-through es a)))))]))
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
     (define es (md-visible-deletion s doc a b))
     (and (pair? es) (cons es (map-through es c)))]))

;; Whether the skip line starting at ls is a thematic break's (drawn as a rule).
(define (rule-line? s doc ls)
  (define t (editor-state-text s))
  (for/or ([v (in-list (line-spans doc t ls))]) (eq? (vector-ref v 2) 'rule)))

;; Typing str at the caret (from = to): a space at a styled word's edge goes outside its delimiters.
;; Over a selection: the visible deletion, then str where the selection started.
(define (plan-insert s doc from to str)
  (cond
    [(< from to)
     ;; the spans keep their markup (typing over a bold word types bold), and the text goes where
     ;; the first visible character deleted was, inside any delimiters before it
     (define es (md-visible-deletion s doc from to #:keep-spans? #t))
     (define at (if (pair? es) (car (car es)) from))
     (define combined
       (if (and (pair? es) (= (car (car es)) at))
           (cons (list at (cadr (car es)) str) (cdr es))
           (cons (list at at str) es)))
     (cons combined (+ (map-through es at) (string-length str)))]
    [(and (positive? (string-length str)) (char-whitespace? (string-ref str 0)))
     (define-values (a b) (hidden-cluster s from))
     (define t (editor-state-text s))
     (define len (text-length t))
     (define (visible-char? p) (and (>= p 0) (< p len) (not (char-whitespace? (text-char-ref t p))) (not (hidden-at s p))))
     (define inline? (and a (for/or ([v (in-list (line-spans doc t from))])
                              (and (eq? (vector-ref v 2) 'inline) (< (vector-ref v 0) b) (> (vector-ref v 1) a)))))
     (cond
       [(not inline?) #f]
       ;; inside a closing delimiter: after it
       [(and (= from a) (visible-char? (sub1 a)) (not (visible-char? b)))
        (cons (list (list b b str)) (+ b (string-length str)))]
       ;; inside an opening delimiter: before it
       [(and (= from b) (visible-char? b) (not (visible-char? (sub1 a))))
        (cons (list (list a a str)) (+ a (string-length str)))]
       [else #f])]
    [else #f]))

;; ---- what shows: Find and Copy ------------------------------------------------------------------

;; The text of [from, to) as Formatted shows it, without its hidden markup: (cons string index), where
;; index is a vector of the source position of each shown character, and one more entry, to. #f in
;; Source or outside Markdown. Find searches it (ui/find-bar.rkt) and maps matches back.
(define (md-visible-text s [from 0] [to (text-length (editor-state-text s))])
  (define doc (formatted-doc s))
  (and doc
       (let* ([t (editor-state-text s)]
              [src (text-ref-string t from to)]
              [spans (hidden-spans doc from to)]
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
(define (node-delimiters t x)
  (define a (md:inline-start x)) (define b (md:inline-end x))
  (define src (text-ref-string t a b))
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

;; Copy in Formatted: (cons plain markdown) for [from, to), or #f in Source. plain is what shows (the
;; system clipboard gets it: a mail or a Word document receives the words, not the markup); markdown
;; is the fragment as Markdown, the spans cut by the selection closed again (`**bo` -> `**bo**`), and
;; for a selection of several lines, the first line's prefix (its `- ` or `> `) too.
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
         (define md
           (string-append
            (apply string-append (for/list ([x (in-list opens)]) (let-values ([(o c) (node-delimiters t x)]) o)))
            (text-ref-string t from* to)
            (apply string-append (for/list ([x (in-list closes)]) (let-values ([(o c) (node-delimiters t x)]) c)))))
         (cons (car (md-visible-text s from to)) md))))

;; The last Copy from a Formatted note: (cons plain markdown), or #f. Pasting into a Markdown note
;; while the clipboard still holds plain gives markdown, so the formatting comes along.
(define last-copy #f)
(define (markdown-state? s)
  (and (state-has-structure? s) (eq? (structure-provider (state-structure s)) markdown-structure-provider)))
(define (md-copy-filter s from to)
  (define c (md-copy-text s from to))
  (set! last-copy c)
  (and c (car c)))
(define (md-paste-text s str)
  (if (and last-copy (markdown-state? s) (string=? str (car last-copy))) (cdr last-copy) str))

(set-view-delete-planner! md-plan)
(set-view-clipboard-filters! md-copy-filter md-paste-text)
