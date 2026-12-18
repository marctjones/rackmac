#lang racket/base
;; Formatted styles for Markdown in the engine's view: F1's file (docs/TEXT-ENGINE-DESIGN.md §8, Phase
;; 4, F0 "Who owns which part of the view"; F1's "as built" note there).
;;
;; The marks come from the structure field (structure.rkt: Markdown's provider, one parse shared with
;; the Outline and the other features), through rackmac-markdown's `style-runs`, the same role stacks
;; md-style.rkt folds into text% styles. Each run's stack (outermost first) folds into one set of
;; effects (`stack->fx`, the fold md-style.rkt does, rewritten here without racket/gui), which
;; becomes at most two `mark` decorations:
;;   a text-style (view-kinds.rkt)   size, weight, slant, face, ink: drawn as the text's own font
;;   a mark-style (mark-style.rkt)   the code's sunk paper (a background) and a link's underline
;; Runs are disjoint and already folded, so the marks do not nest (the layout's merge never has to
;; fold them: a table's size rule and markup's "never underlined" could not be said by merging), and
;; adjacent runs with the same spec are one mark.
;;
;; Kept incrementally. The field holds the set and the document it was made from. A transaction that
;; changes the text maps the set through the change and restyles only what the structure's change
;; report says may look different (its ranges and its changed blocks), widened to the marks that
;; meet them; when the marks found there are the ones the mapped set already holds (typing inside a
;; run), the mapped set is kept as it is, and only otherwise filtered (O(n) in its marks: the
;; decoration set has no range removal). A new provider (the tab's Language installed), a new view
;; or a state with no report for its last change rebuilds everything.
;;
;; Formatted and Source are two decoration sets over the same text: the field's view, 'formatted or
;; 'source, changed by `md-view-effect` (`md-view-transaction`), never a character, never undo.
;; Source is Markdown Source on text% (md-view.rkt, highlight.rkt's regex coloring): the text in the
;; code face, an ATX heading's line bold in `heading`, an inline code span in `string`; it reads
;; lines, not the parse, so it never forces an inline tree. Only the view's set is built.
;;
;; `~~` is a mark-style 'strike, which F0b's view draws (before F0b the view draws it as a wave).
;; List and quote indents are `line` decorations in a field of their own (the end of this file);
;; Source's uncentered measure and code line spacing are the view's, asked through view-kinds.rkt's
;; page look (register-page-look! below).
(require racket/list racket/string
         "../text-lib.rkt" "view-kinds.rkt" "mark-style.rkt" "engine-extensions.rkt" "structure.rkt"
         "line-decorations.rkt"
         (prefix-in md: "../markdown-lib.rkt")
         (only-in "../doc-style.rkt" heading-size document-style-size)
         (only-in "../md-heading-state.rkt" heading-keyword-style-role sync-heading-keywords!)
         (only-in "live-docs.rkt" each-live-doc!)
         (only-in "../hook.rkt" add-hook!))
(provide md-styles-extension md-styles-field heading-text-style
         hidden-spans                                ; the hidden markup's spans (tests, editing)
         ;; the fold, for tests against md-style.rkt's text% styles
         (struct-out fx) plain-fx apply-role stack->fx fx->text-style fx->mark-style
         markdown-style-marks
         ;; the view: 'formatted or 'source
         md-view-effect md-view-transaction state-md-view state-source-view?
         md-styles-build-count)   ; how many builds ran (tests of the memo below)

;; ---- the fold: md-style.rkt's apply-role and stack->fx, without racket/gui ------------------------

;; What a role does to the text (UI-DESIGN §2.2). size multiplies the size so far; face 'mono or #f;
;; fg and bg ui/tokens.rkt roles or #f; underline 'on (a link's), 'strike (~~), 'off or #f.
(struct fx (size bold? italic? face fg bg underline) #:transparent)
(define plain-fx (fx 1.0 #f #f #f #f #f #f))

(define (apply-role f role)
  (define (with #:size [size 1.0] #:bold [bold #f] #:italic [italic #f] #:face [face #f]
                #:fg [fg #f] #:bg [bg #f] #:underline [underline #f])
    (fx (* (fx-size f) size) (or bold (fx-bold? f)) (or italic (fx-italic? f))
        (or face (fx-face f)) (or fg (fx-fg f)) (or bg (fx-bg f))
        (or underline (fx-underline f))))
  (case role
    [(heading-1 heading-2 heading-3 heading-4 heading-5 heading-6)
     (define n (- (char->integer (string-ref (symbol->string role) 8)) 48))
     (with #:size (heading-size n) #:bold #t #:fg 'heading)]
    ;; markup is de-emphasized, never hidden; never underlined, even inside a link
    [(markup) (struct-copy fx (with #:size 0.8 #:fg 'text-2) [underline 'off])]
    [(strong) (with #:bold #t)]
    [(keyword-open) (with #:bold #t #:fg 'error)]
    [(keyword-waiting) (with #:bold #t #:fg 'warning)]
    [(keyword-done) (with #:bold #t #:fg 'success)]
    [(keyword) (with #:bold #t)]
    [(emph) (with #:italic #t)]
    [(code code-block) (with #:size (document-style-size 'code) #:face 'mono #:bg 'line-highlight)]
    [(front-matter) (with #:size (document-style-size 'code) #:face 'mono #:fg 'text-2)]
    ;; a pipe table: the mono face at the code size, every character in it (stack->fx)
    [(table) (with #:size (document-style-size 'code) #:face 'mono)]
    ;; one line per mark-style: inside ~~ a link keeps the strike (its accent ink still says link)
    [(link wiki-link image)
     (with #:fg 'accent #:underline (if (eq? (fx-underline f) 'strike) 'strike 'on))]
    ;; a line through the text (F0b's 'strike), not through its ~~ (markup sets 'off)
    [(strike) (if (eq? (fx-underline f) 'off) f (with #:underline 'strike))]
    [(tag) (with #:fg 'accent)]
    [(quote html task-done) (with #:fg 'text-2)]
    [(task-cancelled) (with #:fg 'text-disabled)]
    [else f]))                ; link-dest, date: markup only

;; In a table every character keeps the table's size (markup and code spans would narrow a column).
(define (stack->fx roles)
  (define f (for/fold ([f plain-fx]) ([r (in-list roles)]) (apply-role f r)))
  (if (memq 'table roles)
      (struct-copy fx f [size (fx-size (apply-role plain-fx 'table))])
      f))

;; The text-style an fx draws with, or #f when it changes nothing of the font or the ink.
(define (fx->text-style f)
  (and (or (not (= (fx-size f) 1.0)) (fx-bold? f) (fx-italic? f) (fx-face f) (fx-fg f))
       (text-style (fx-size f) (fx-bold? f) (fx-italic? f) (fx-face f) (fx-fg f))))
;; The mark-style: the background, and a link's underline or a strike (in the text's ink), or #f.
(define (fx->mark-style f)
  (define line (case (fx-underline f) [(on) 'straight] [(strike) 'strike] [else #f]))
  (define u? (and line #t))
  (and (or (fx-bg f) u?)
       ;; the underline's color only when there is one, so code and its backticks are one mark
       (make-mark-style #:background (fx-bg f) #:underline line
                        #:underline-color (if u? (or (fx-fg f) 'text) 'text))))

;; ---- runs to marks ---------------------------------------------------------------------------------

;; Level n's heading style (the f0 view test's oracle for the sizes).
(define (heading-text-style n) (fx->text-style (stack->fx (list (string->symbol (format "heading-~a" n))))))

;; A keyword run's plain `keyword` role becomes its state's (md-style.rkt's resolved-roles).
(define (resolved-roles r)
  (define roles (md:run-roles r))
  (if (memq 'keyword roles)
      (for/list ([role (in-list roles)]) (if (eq? role 'keyword) (heading-keyword-style-role (md:run-node r)) role))
      roles))

;; The tables that meet [from, to), as (start . end), in order: found by walking only the blocks
;; that meet it (md-style.rkt asks block-layouts, which walks the whole document).
(define (table-spans doc from to)
  (define (meets? b) (and (< (md:block-start b) to) (> (md:block-end b) from)))
  (define (kids b)
    (cond [(md:document? b) (md:document-children b)]
          [(md:block-quote? b) (md:block-quote-children b)]
          [(md:list-block? b) (md:list-block-children b)]
          [(md:list-item? b) (md:list-item-children b)]
          [else '()]))
  (reverse
   (let walk ([bs (kids doc)] [acc '()])
     (for/fold ([acc acc]) ([b (in-list bs)] #:when (meets? b))
       (if (md:table? b) (cons (cons (md:block-start b) (md:block-end b)) acc) (walk (kids b) acc))))))

;; md-style.rkt's with-table-roles: every run inside a table gets an outermost 'table role, split
;; where it crosses a table's edge.
(define (with-table-roles runs spans)
  (if (null? spans)
      runs
      (let loop ([rs runs] [spans spans] [acc '()])
        (cond
          [(null? rs) (reverse acc)]
          [else
           (define r (car rs))
           (define s (md:run-start r)) (define e (md:run-end r))
           (define spans* (let skip ([sp spans]) (if (and (pair? sp) (<= (cdr (car sp)) s)) (skip (cdr sp)) sp)))
           (cond
             [(or (null? spans*) (<= e (car (car spans*)))) (loop (cdr rs) spans* (cons r acc))]
             [else
              (define ts (car (car spans*))) (define te (cdr (car spans*)))
              (cond
                [(< s ts) (loop (list* (md:run s ts (md:run-roles r) (md:run-node r))
                                       (md:run ts e (md:run-roles r) (md:run-node r)) (cdr rs))
                                spans* acc)]
                [(> e te) (loop (list* (md:run s te (md:run-roles r) (md:run-node r))
                                       (md:run te e (md:run-roles r) (md:run-node r)) (cdr rs))
                                spans* acc)]
                [else (loop (cdr rs) spans* (cons (md:run s e (cons 'table (md:run-roles r)) (md:run-node r)) acc))])])]))))

;; A role stack's two specs, cached: a note has a few dozen distinct stacks.
(define spec-cache (make-hash))
(define (specs-of roles)
  (hash-ref! spec-cache roles
             (lambda () (let ([f (stack->fx roles)]) (cons (fx->text-style f) (fx->mark-style f))))))

;; ---- hidden markup --------------------------------------------------------------------------------
;; The Formatted view shows the rendered note: no Markdown markup (UI-DESIGN §2.2.1, decided
;; 2026-12-18). The markup's characters stay in the text, styled with a hidden-style
;; (view-kinds.rkt): no width, not drawn, the caret never stops strictly inside them. What is
;; hidden, read from the parse's tokens and nodes, never from a scan of the text of its own:
;;   inline    the delimiters of emphasis, strong, strikethrough and code spans; a link's or an
;;             image's `[`, `](dest "title")` or `][label]`, an autolink's `<` `>`; a wiki link's
;;             `[[`, `]]` and, with an alias, its `Target|`; backslash escapes; a hard break's
;;             marker; an inline HTML comment
;;   prefix    an ATX heading's `#`s and the spaces after them (and a closing `#` sequence); a
;;             quote's `>` and one space; a bullet and the spaces after it (drawn as a bullet by the
;;             indents' field below); the space after a task's checkbox; an indented code block's
;;             indent
;;   lines     (skip: the caret passes over the line) a code fence and its info string, a setext
;;             underline, a thematic break (drawn as a rule), an HTML comment block, a link
;;             reference definition
;; A bullet and a list number are drawn in the margin by the indents' field (line-layout/painted).
;; Kept visible: an entity (`&amp;`), a tag's `#`,
;; front matter (folded, md-engine-folds.rkt), and tables (pipes and the delimiter row, in the
;; table's mono face, as before: no grid layout yet).
;; A span: (vector from to kind size), kind 'inline, 'prefix, 'line (skip) or 'rule (skip, drawn as
;; a rule); size: a multiplier of the run's size for 'line (a thin row), else #f.
(define thin-size 0.45)
(define skip-kinds '(line rule))

(define (block-kids b)
  (cond [(md:document? b) (md:document-children b)]
        [(md:block-quote? b) (md:block-quote-children b)]
        [(md:list-block? b) (md:list-block-children b)]
        [(md:list-item? b) (md:list-item-children b)]
        [else '()]))

;; The hidden spans of doc that meet [from, to), clipped to it, sorted and disjoint.
(define (hidden-spans doc from to)
  (define src (md:document-text doc))
  (define n (string-length src))
  (define acc '())
  (define (add! a b kind [size #f])
    (let ([a (max a from)] [b (min b to)])
      (when (< a b) (set! acc (cons (vector a b kind size) acc)))))
  (define (ls p) (let loop ([q p]) (if (and (> q 0) (not (char=? (string-ref src (sub1 q)) #\newline))) (loop (sub1 q)) q)))
  (define (le p) (let loop ([q p]) (if (and (< q n) (not (char=? (string-ref src q) #\newline))) (loop (add1 q)) q)))
  (define (spaces-after p) (let loop ([q p]) (if (and (< q n) (memv (string-ref src q) '(#\space #\tab))) (loop (add1 q)) q)))
  (define (spaces-before p) (let loop ([q p]) (if (and (> q 0) (memv (string-ref src (sub1 q)) '(#\space #\tab))) (loop (sub1 q)) q)))
  (define (line! p kind [size thin-size]) (add! (ls p) (le p) kind size))
  (define (lines! a b kind)                 ; every line from the one holding a to the one holding b
    (let loop ([p (ls a)])
      (when (and (< p n) (<= p (max a (sub1 b))))
        (line! p kind)
        (loop (add1 (le p))))))
  (define (meets? a b) (and (<= a to) (>= b from)))
  (define (tok-hide! t)
    (case (md:token-role t)
      ;; (and the spaces before a marker: a nested item's indent is the indents' field's to draw)
      [(heading-marker bullet ordered-marker) (add! (spaces-before (md:token-start t)) (spaces-after (md:token-end t)) 'prefix)]
      [(quote-marker)
       (add! (spaces-before (md:token-start t)) (if (and (< (md:token-end t) n) (char=? (string-ref src (md:token-end t)) #\space))
                                    (add1 (md:token-end t))
                                    (md:token-end t))
             'prefix)]
      [(task-marker)
       (when (and (< (md:token-end t) n) (char=? (string-ref src (md:token-end t)) #\space))
         (add! (md:token-end t) (add1 (md:token-end t)) 'prefix))]
      [(setext-underline fence fence-info refdef-label refdef-dest refdef-title) (line! (md:token-start t) 'line)]
      [else (void)]))
  (define (walk-block b)
    (when (meets? (md:block-start b) (md:block-end b))
      (cond
        [(md:heading? b)
         (define ts (md:block-tokens b))
         (cond
           [(md:heading-setext? b) (for-each tok-hide! ts)]
           [else
            (define marks (filter (lambda (t) (eq? (md:token-role t) 'heading-marker)) ts))
            (when (pair? marks)
              (define m0 (car marks))
              (add! (md:token-start m0) (spaces-after (md:token-end m0)) 'prefix)
              (for ([m (in-list (cdr marks))])          ; the closing sequence, and the spaces around it
                (add! (spaces-before (md:token-start m)) (spaces-after (md:token-end m)) 'inline)))])
         (walk-inlines (md:block-inlines b))]
        [(md:paragraph? b) (walk-inlines (md:block-inlines b))]
        [(md:code-block? b)
         (for-each tok-hide! (md:block-tokens b))
         ;; the indent before each content line (an indented block's four spaces, a fenced block's
         ;; in a list item), from its line's start or its quote markers
         (for ([l (in-list (md:code-block-lines b))])
           (define cs (car l))
           (define a (spaces-before cs))
           (when (< a cs) (add! a cs 'prefix)))]
        [(md:thematic-break? b) (add! (ls (md:block-start b)) (le (md:block-start b)) 'rule 1.0)]
        [(md:html-block? b)
         (when (regexp-match? #px"^\\s*<!--" src (md:block-start b) (min n (+ 8 (md:block-start b))))
           (lines! (md:block-start b) (md:block-end b) 'line))]
        [(md:link-ref-def? b) (lines! (md:block-start b) (md:block-end b) 'line)]
        [(or (md:table? b) (md:front-matter? b)) (void)]
        [else
         (for-each tok-hide! (md:block-tokens b))
         (for-each walk-block (block-kids b))])))
  (define (hide-tokens! x) (for ([t (in-list (md:inline-tokens x))]) (add! (md:token-start t) (md:token-end t) 'inline)))
  (define (walk-inlines xs) (for-each walk-inline xs))
  (define (walk-inline x)
    (when (meets? (md:inline-start x) (md:inline-end x))
      (cond
        [(or (md:emph? x) (md:strong? x) (md:strike? x))
         (hide-tokens! x)
         (walk-inlines (cond [(md:emph? x) (md:emph-children x)] [(md:strong? x) (md:strong-children x)] [else (md:strike-children x)]))]
        [(md:code-span? x) (hide-tokens! x)]
        [(or (md:link? x) (md:image? x))
         (define kids (if (md:link? x) (md:link-children x) (md:image-children x)))
         (define kind (if (md:link? x) (md:link-kind x) (md:image-kind x)))
         (cond
           [(eq? kind 'literal) (void)]
           [(or (eq? kind 'autolink) (null? kids)) (hide-tokens! x)]
           [else
            (add! (md:inline-start x) (md:inline-start (car kids)) 'inline)
            (add! (md:inline-end (last kids)) (md:inline-end x) 'inline)
            (walk-inlines kids)])]
        [(md:wiki-link? x)
         (define pipe (for/first ([t (in-list (md:inline-tokens x))] #:when (eq? (md:token-role t) 'wiki-pipe)) t))
         (if pipe
             (begin (add! (md:inline-start x) (md:token-end pipe) 'inline)
                    (for ([t (in-list (md:inline-tokens x))] #:when (eq? (md:token-role t) 'wiki-close))
                      (add! (md:token-start t) (md:token-end t) 'inline)))
             (hide-tokens! x))]
        [(md:raw-html? x)
         (when (regexp-match? #rx"^<!--" src (md:inline-start x) (md:inline-end x))
           (add! (md:inline-start x) (md:inline-end x) 'inline))]
        [(md:hard-break? x)
         ;; the marker: a backslash, or the spaces before the line break
         (for ([t (in-list (md:inline-tokens x))]) (add! (md:token-start t) (md:token-end t) 'inline))]
        [(md:text? x)
         (for ([t (in-list (md:inline-tokens x))] #:when (eq? (md:token-role t) 'escape))
           (add! (md:token-start t) (md:token-end t) 'inline))]
        [else (void)])))
  (for-each walk-block (md:document-children doc))
  (merge-hidden (sort acc < #:key (lambda (v) (vector-ref v 0)))))

;; Sorted spans made disjoint: where two overlap or meet, a skip line's span wins (the whole line is
;; one), else they join (the earlier's kind).
(define (merge-hidden vs)
  (reverse
   (for/fold ([out '()]) ([v (in-list vs)])
     (cond
       [(and (pair? out) (< (vector-ref v 0) (vector-ref (car out) 1)))
        (define o (car out))
        (define skip? (memq (vector-ref v 2) skip-kinds))
        (cons (vector (vector-ref o 0) (max (vector-ref o 1) (vector-ref v 1))
                      (if skip? (vector-ref v 2) (vector-ref o 2)) (if skip? (vector-ref v 3) (vector-ref o 3)))
              (cdr out))]
       [else (cons v out)]))))

;; The text-style of hidden characters whose run has roles: the run's own size, weight, slant and
;; face (so a heading's row keeps its height), times the span's size for a thin line.
(define hidden-cache (make-hash))
(define (hidden-spec roles kind size)
  (hash-ref! hidden-cache (list roles kind size)
             (lambda ()
               (define f (stack->fx (remq* '(markup) roles)))
               (hidden-style (* (fx-size f) (or size 1.0)) (fx-bold? f) (fx-italic? f) (fx-face f) #f
                             (and (memq kind skip-kinds) #t)))))

;; runs cut at the hidden spans' edges: a list of (cons run span-or-#f).
(define (runs-with-hidden runs spans)
  (let loop ([rs runs] [sp spans] [acc '()])
    (cond
      [(null? rs) (reverse acc)]
      [else
       (define r (car rs))
       (define s (md:run-start r)) (define e (md:run-end r))
       (define sp* (let skip ([sp sp]) (if (and (pair? sp) (<= (vector-ref (car sp) 1) s)) (skip (cdr sp)) sp)))
       (define (cut a b) (md:run a b (md:run-roles r) (md:run-node r)))
       (cond
         [(or (null? sp*) (<= e (vector-ref (car sp*) 0))) (loop (cdr rs) sp* (cons (cons r #f) acc))]
         [else
          (define h (car sp*))
          (define hs (vector-ref h 0)) (define he (vector-ref h 1))
          (cond
            [(< s hs) (loop (list* (cut s hs) (cut hs e) (cdr rs)) sp* acc)]
            [(> e he) (loop (list* (cut s he) (cut he e) (cdr rs)) sp* acc)]
            [else (loop (cdr rs) sp* (cons (cons r h) acc))])])])))

;; The Formatted marks of doc over [from, to): adjacent runs with the same spec are one mark.
(define (markdown-style-marks doc from to)
  (define runs (with-table-roles (md:style-runs doc #:start from #:end to) (table-spans doc from to)))
  ;; open text mark and open mark-style mark: (vector start end spec) or #f
  (define-values (acc t m)
    (for/fold ([acc '()] [t #f] [m #f]) ([rh (in-list (runs-with-hidden runs (hidden-spans doc from to)))])
      (define r (car rh)) (define h (cdr rh))
      (define roles (resolved-roles r))
      (define sp (cond [h (cons (hidden-spec roles (vector-ref h 2) (vector-ref h 3)) #f)]
                       [(null? roles) '(#f . #f)]
                       [else (specs-of roles)]))
      (define s (md:run-start r)) (define e (md:run-end r))
      (define (step acc open spec)
        (cond
          [(and open spec (= (vector-ref open 1) s) (equal? (vector-ref open 2) spec))
           (vector-set! open 1 e) (values acc open)]
          [else
           (values (if open (cons open acc) acc) (and spec (vector s e spec)))]))
      (define-values (acc1 t1) (step acc t (car sp)))
      (define-values (acc2 m1) (step acc1 m (cdr sp)))
      (values acc2 t1 m1)))
  (for/list ([v (in-list (reverse (append (filter values (list m t)) acc)))]
             #:when (< (vector-ref v 0) (vector-ref v 1)))
    (decoration-mark (vector-ref v 0) (vector-ref v 1) (vector-ref v 2))))

;; ---- Source: highlight.rkt's Markdown coloring ---------------------------------------------------

(define source-text-style (text-style 1.0 #f #f 'mono #f))
(define source-heading-style (text-style 1.0 #t #f 'mono 'heading))
(define source-code-style (text-style 1.0 #f #f 'mono 'string))

;; One line's Source marks (the whole text's code face is one mark, kept apart: source-base).
(define (source-line t from to)
  (define line (text-ref-string t from to))
  (cond
    [(regexp-match? #px"^#{1,6} " line) (if (< from to) (list (decoration-mark from to source-heading-style)) '())]
    [else
     (for/list ([m (in-list (regexp-match-positions* #px"`[^`\n]+`" line))])
       (decoration-mark (+ from (car m)) (+ from (cdr m)) source-code-style))]))
(define (source-span t from to)
  (for*/list ([l (in-range (text-offset->line t from) (add1 (text-offset->line t to)))]
              [d (in-list (source-line t (text-line->offset t l) (text-line-end t l)))])
    d))
(define (source-base t)
  (if (> (text-length t) 0) (list (decoration-mark 0 (text-length t) source-text-style)) '()))

;; ---- the field ---------------------------------------------------------------------------------------

;; set: the decorations; doc: the Markdown document they were made from (#f: none, the structure is
;; not Markdown's); view: 'formatted or 'source. For the view's text-style runs (F0b,
;; register-style-source! below): gen, this value's number; base, the number of the value it was
;; made from (#f when built afresh); regions, where it differs from that one beyond the lines the edit
;; touched, as (from . to) in its text, or 'all.
(struct md-styles (set doc view gen base regions))
(define gens 0)
(define (next-gen!) (set! gens (add1 gens)) gens)
(define (styles set doc view #:from [from #f] #:regions [regions 'all])
  (md-styles set doc view (next-gen!) (and from (md-styles-gen from)) (if from regions 'all)))

;; value: 'formatted or 'source.
(define md-view-effect (effect-type 'md-view))
(define (md-view-transaction s view)
  (unless (memq view '(formatted source)) (raise-argument-error 'md-view-transaction "(or/c 'formatted 'source)" view))
  (make-transaction s #:effects (list (effect md-view-effect view))))

(define (markdown-doc s)
  (and (state-has-structure? s)
       (let ([st (state-structure s)])
         (and (eq? (structure-provider st) markdown-structure-provider) (structure-root st)))))

(define (build doc view t)
  (define e (and doc (hash-ref build-memo view #f)))
  (define hit (and e (let ([v (ephemeron-value e)]) (and v (eq? (car v) doc) (eq? (cadr v) t) (caddr v)))))
  (or hit
      (let ([v (build* doc view t)])
        (when doc (hash-set! build-memo view (make-ephemeron doc (list doc t v))))
        v)))
;; The last build of each view, for a split's other pane (E2: text-engine/document.rkt's
;; markdown-deriver, which applies its view to the shared state again after any change). A change
;; that leaves the parse and the text as they were (spell check's, Find's or an extension's marks, a
;; heading's hover, the caret) builds nothing: the parse and the text are compared by identity
;; (eq?), never by value. Everything else build reads is the style sheet (doc-style.rkt's sizes)
;; and the heading-state keywords (a setting); the colors are roles the view resolves when it draws.
;; The memo is forgotten when either changes, and on a theme change. One entry per view, held by
;; an ephemeron on the parse: a closed note's build is not kept alive.
(define build-memo (make-hasheq))       ; view -> (ephemeron doc (list doc text value))
(define builds 0)
(define (md-styles-build-count) builds)
(add-hook! 'theme-changed (lambda _ (hash-clear! build-memo)))
;; Every open note follows a change of the style sheet (a heading's size: its marks are made again)
;; or of the heading keywords (its text is parsed again: a word becomes a keyword, or stops being
;; one, with no edit). Neither is an edit: no undo step, the note stays unmodified. One hook does
;; it all in order, since same-priority hooks run newest first (md-heading-state.rkt): the parser's
;; keywords, then the caches, then the notes.
(define md-restyle-effect (effect-type 'md-restyle))
;; Through live-docs.rkt: a note inside an edit group is restyled when the group ends.
(define (each-open-note! make-transaction)
  (each-live-doc!
   (lambda (s dispatch!)
     (when (and (markdown-doc s) (with-handlers ([exn:fail? (lambda (e) #f)]) (state-field-ref s md-styles-field) #t))
       (dispatch! (make-transaction s))))))
(add-hook! 'document-styles-changed
           (lambda _
             (hash-clear! spec-cache) (hash-clear! hidden-cache) (hash-clear! build-memo)
             (each-open-note! (lambda (s) (make-transaction s #:effects (list (effect md-restyle-effect #t)))))))
(add-hook! 'setting-changed
           (lambda (name . _)
             (hash-clear! build-memo)
             (when (eq? name 'heading-state-keywords)
               (sync-heading-keywords!)
               (each-open-note! structure-reparse-transaction))))
(define (build* doc view t)
  (set! builds (add1 builds))
  (styles (cond
               [(not doc) (decoration-set)]
               [(eq? view 'source) (decoration-set (append (source-base t) (source-span t 0 (text-length t))))]
               [else (decoration-set (markdown-style-marks doc 0 (string-length (md:document-text doc))))])
          doc view))

;; Sorted, merged (from . to).
(define (merge-spans spans)
  (let loop ([xs (sort spans < #:key car)] [acc '()])
    (cond
      [(null? xs) (reverse acc)]
      [(and (pair? acc) (<= (car (car xs)) (cdr (car acc))))
       (loop (cdr xs) (cons (cons (car (car acc)) (max (cdr (car acc)) (cdr (car xs)))) (cdr acc)))]
      [else (loop (cdr xs) (cons (car xs) acc))])))

(define (decoration<? a b)
  (or (< (decoration-from a) (decoration-from b))
      (and (= (decoration-from a) (decoration-from b))
           (or (< (decoration-to a) (decoration-to b))
               (and (= (decoration-to a) (decoration-to b))
                    (string<? (format "~s" (decoration-spec a)) (format "~s" (decoration-spec b))))))))

;; The mapped set with the marks over `regions` replaced by `fresh` (each region widened first to
;; the marks that meet it, so no mark is cut). Kept as it is when it already holds them. Returns the
;; set and the regions it changed ('() when kept). points?: make-marks is asked for empty regions too
;; (an empty line's indent is a decoration at a point).
(define (restyle mapped regions make-marks len #:points? [points? #f])
  (define widened
    (let widen ([rs (merge-spans regions)])
      (define rs* (merge-spans
                   (for/list ([r (in-list rs)])
                     (define ds (decorations-in mapped (car r) (max (cdr r) (add1 (car r)))))
                     (cons (apply min (car r) (map decoration-from ds)) (min len (apply max (cdr r) (map decoration-to ds)))))))
      (if (equal? rs* rs) rs (widen rs*))))
  (define (inside? d) (for/or ([r (in-list widened)]) (and (<= (car r) (decoration-from d)) (<= (decoration-to d) (cdr r)))))
  (define fresh (append-map (lambda (r) (if (or (< (car r) (cdr r)) (and points? (= (car r) (cdr r)))) (make-marks (car r) (cdr r)) '()))
                            widened))
  (define had (remove-duplicates
               (for*/list ([r (in-list widened)] [d (in-list (decorations-in mapped (car r) (max (cdr r) (add1 (car r)))))]) d)))
  (if (equal? (sort fresh decoration<?) (sort had decoration<?))
      (values mapped '())
      (values (for/fold ([set (decoration-set-filter mapped (lambda (d) (not (inside? d))))]) ([d (in-list fresh)])
                (decoration-set-add set d))
              widened)))

(define (update v tr s)
  (define doc (markdown-doc s))
  (define view (or (for/last ([e (in-list (transaction-effects tr))] #:when (effect-of? e md-view-effect)) (effect-value e))
                   (md-styles-view v)))
  (define t (editor-state-text s))
  (define st (and doc (state-structure s)))
  (define rep (and st (structure-report-detail (structure-last-report st))))
  (define restyle? (for/or ([e (in-list (transaction-effects tr))]) (effect-of? e md-restyle-effect)))
  (cond
    [(and (eq? doc (md-styles-doc v)) (eq? view (md-styles-view v)) (not restyle?)) v]
    [(or restyle? (not doc) (not (md-styles-doc v)) (not (eq? view (md-styles-view v)))
         (not (transaction-doc-changed? tr)) (not (md:change-report? rep)))
     (build doc view t)]
    [else
     (define c (transaction-changes tr))
     (define mapped (decoration-set-map (md-styles-set v) c))
     (define len (text-length t))
     (cond
       [(eq? view 'source)
        ;; the code face over the whole text, made again when the text's ends moved past it
        (define base-ok? (for/or ([d (in-list (decorations-in mapped 0 (max 1 len)))])
                           (and (equal? (decoration-spec d) source-text-style) (= 0 (decoration-from d)) (= len (decoration-to d)))))
        (define based (if base-ok?
                          mapped
                          (for/fold ([set (decoration-set-filter mapped (lambda (d) (not (equal? (decoration-spec d) source-text-style))))])
                                    ([d (in-list (source-base t))])
                            (decoration-set-add set d))))
        (define lines (touched-lines c t))
        (define (source-marks from to) (source-span t from to))
        ;; the base mark meets every region: leave it out of the widening and the comparison
        (define others (decoration-set-filter based (lambda (d) (not (equal? (decoration-spec d) source-text-style)))))
        ;; the base mark changes only at the text's ends, on the lines the edit touched
        (define-values (restyled where) (restyle others lines source-marks len))
        (if (eq? restyled others)
            (styles based doc view #:from v #:regions '())
            (styles (for/fold ([set restyled]) ([d (in-list (source-base t))]) (decoration-set-add set d)) doc view
                    #:from v #:regions where))]
       [else
        (define regions
          (append (md:change-report-ranges rep)
                  (for/list ([b (in-list (md:change-report-blocks rep))]) (cons (md:block-start b) (md:block-end b)))))
        (define-values (set where) (restyle mapped regions (lambda (from to) (markdown-style-marks doc from to)) len))
        (styles set doc view #:from v #:regions where)])]))

(define md-styles-field
  (state-field 'md-styles
               #:init (lambda (s) (build (markdown-doc s) 'formatted (editor-state-text s)))
               #:update update))

(define (state-md-view s) (md-styles-view (state-field-ref s md-styles-field)))
;; Whether s is a note shown as Markdown Source: then its other fields draw nothing (no folds, no
;; front-matter summary, no checkboxes, no pictures), but keep what they hold for Formatted.
(define (state-source-view? s)
  (define v (with-handlers ([exn:fail? (lambda (e) #f)]) (state-field-ref s md-styles-field)))
  (and v (eq? 'source (md-styles-view v))))

;; A note in Source is set as text% set it: not centered, at the code's line spacing (view-kinds.rkt).
(register-page-look! (lambda (s) (and (state-source-view? s) 'source)))

(define md-styles-extension
  (list md-styles-field (decoration-provider 'md-styles (lambda (s) (md-styles-set (state-field-ref s md-styles-field))))))
(register-engine-extension! 'markdown 'md-styles md-styles-extension #:priority 200)

;; F0b (the core keeps the view's text-style runs by mapping them, view-kinds.rkt's
;; register-style-source!): what one update restyled, beyond the lines its edit touched, from the
;; regions the field recorded; 'all when new's value was not made from old's. Looked up at run time
;; so this file builds on a core without F0b too (then the view sweeps every mark, as before); a
;; plain require once F0b is on main.
(define (md-styles-dirty old new tr)
  (define o (state-field-ref old md-styles-field))
  (define n (state-field-ref new md-styles-field))
  (cond
    [(eq? o n) '()]
    [(eqv? (md-styles-base n) (md-styles-gen o)) (md-styles-regions n)]
    [else 'all]))
(let ([register (dynamic-require (module-path-index-join "view-kinds.rkt" (variable-reference->module-path-index (#%variable-reference)))
                                 'register-style-source! (lambda () #f))])
  ;; marks only (F0b's #:kinds): the view skips this set when it gathers replaces, widgets and lines
  (when register
    ;; accepted keywords: #f means any; F0b before c128fa6 takes none
    (define-values (_ keys) (procedure-keywords register))
    (if (or (not keys) (memq '#:kinds keys))
        (keyword-apply register '(#:kinds) '((mark)) (list 'md-styles md-styles-dirty))
        (register 'md-styles md-styles-dirty))))

;; ---- list and quote indents, markers, quote rules, code boxes, rules --------------------------------
;; The Formatted view's paragraph margins (UI-DESIGN §2.2): every line of a block inside quotes and
;; list items is indented indent-step px per level. The markup is hidden (above), so what it showed
;; is drawn (view-kinds.rkt's line-layout/painted): a list item's bullet (•, ◦, ▪ by list level) or
;; number (as written: `3.`, `2)`) right-aligned in the margin left of its first line, whose text
;; starts where the rows it wraps to start; a task item's checkbox hangs there instead (indent less
;; its width, hang its width); a quote's rule left of its lines, one per quote level; a code block's
;; box (`line-highlight` from its indent to the wrap width, fence lines included: they are thin
;; rows); a thematic break's rule. One `line` decoration per such line, at its start, in a field of
;; their own, declared line-layouts only (view-kinds.rkt's #:kinds), which the layout looks up a line
;; at a time rather than gathering them all after every edit. Kept as the marks are: mapped through
;; an edit, read again over the lines of the change report's ranges and blocks. Nothing in Source.
(define indent-step 24)
(define hang-indent 16)            ; (the old de-emphasized marker's hang; kept for reference)
(define checkbox-hang 19)          ; md-engine-inline.rkt's box and gap
(define rule-x 6)                  ; a quote's rule, from the quote's own indent
(define bullets #("•" "◦" "▪"))

;; The indents of the lines that start in [from, to], of doc over text t. Blocks are matched by the
;; whole lines from the one holding `from` to the one holding `to` (a region may end at a line's start,
;; before the block on that line starts).
(define (indent-decorations doc t from to)
  (define line-from (text-line->offset t (text-offset->line t from)))
  (define line-to (text-line-end t (text-offset->line t to)))
  (define src (md:document-text doc))
  (define (meets? b) (and (<= (md:block-start b) line-to) (>= (md:block-end b) line-from)))
  (define acc '())
  (define (line! pos spec)
    (when (<= from pos to) (set! acc (cons (decoration-line pos spec) acc))))
  ;; a leaf at depth d (quotes and items around it); rules: the quotes' rules' x; item: the list
  ;; item it is the first block of, or #f, with its marker (a string, 'task or #f)
  (define (leaf! b depth rules item marker)
    (define band (and (md:code-block? b) 'line-highlight))
    (define hr? (md:thematic-break? b))
    (when (or (> depth 0) band hr?)
      (define left (* indent-step depth))
      (define l0 (text-offset->line t (md:block-start b)))
      (define marker-line (and item (text-offset->line t (md:block-start item))))
      ;; an indented code block's box ends at its last line of code (its span holds the blank lines after)
      (define l1 (if (and band (not (md:code-block-fenced? b)) (pair? (md:code-block-lines b)))
                     (text-offset->line t (car (last (md:code-block-lines b))))
                     (text-offset->line t (md:block-end b))))
      (for ([l (in-range (max l0 (text-offset->line t from)) (add1 (min l1 (text-offset->line t to))))])
        (define pos (text-line->offset t l))
        (define first? (eqv? l marker-line))
        (line! pos
               (cond
                 [(and first? (eq? marker 'task))
                  (line-layout/painted (max 0 (- left checkbox-hang)) checkbox-hang 'left #f rules band hr?)]
                 [else (line-layout/painted left 0 'left (and first? marker) rules band hr?)])))))
  (define (item-marker item level)
    (cond
      [(md:list-item-task item) 'task]
      [else
       (define t (for/first ([k (in-list (md:block-tokens item))] #:when (memq (md:token-role k) '(bullet ordered-marker))) k))
       (cond
         [(not t) #f]
         [(eq? (md:token-role t) 'bullet) (vector-ref bullets (min 2 level))]
         [else (substring src (md:token-start t) (md:token-end t))])]))
  (let walk ([bs (md:document-children doc)] [depth 0] [rules '()] [level 0] [item #f] [marker #f])
    (for ([b (in-list bs)] [i (in-naturals)] #:when (meets? b))
      (define first-of (and (= i 0) item))
      (cond
        [(md:block-quote? b)
         (walk (md:block-quote-children b) (add1 depth) (append rules (list (+ rule-x (* indent-step depth)))) level #f #f)]
        [(md:list-block? b) (walk (md:list-block-children b) depth rules level #f #f)]
        [(md:list-item? b)
         (define m (item-marker b level))
         (if (null? (md:list-item-children b))
             (leaf! b (add1 depth) rules b m)             ; an empty item: its marker as any item's
             (walk (md:list-item-children b) (add1 depth) rules (add1 level) b m))]
        [else (leaf! b depth rules first-of (and first-of marker))])))
  (reverse acc))

(define md-indents-field
  (state-field 'md-indents
               #:init (lambda (s) (indents-build (markdown-doc s) (editor-state-text s)))
               #:update (lambda (v tr s) (indents-update v tr s))))
(define (indents-build doc t)
  (styles (if doc (decoration-set (indent-decorations doc t 0 (text-length t))) (decoration-set)) doc 'formatted))
(define (indents-update v tr s)
  (define doc (markdown-doc s))
  (define t (editor-state-text s))
  (define st (and doc (state-structure s)))
  (define rep (and st (structure-report-detail (structure-last-report st))))
  (cond
    [(eq? doc (md-styles-doc v)) v]
    [(or (not doc) (not (md-styles-doc v)) (not (transaction-doc-changed? tr)) (not (md:change-report? rep)))
     (indents-build doc t)]
    [(and (not (md:change-report-structure-changed? rep)) (edits-inside-lines? tr t))
     ;; typing inside a line of text, no line made, joined, emptied or filled: every block keeps
     ;; its lines, so every indent is where it was, moved
     (styles (decoration-set-map (md-styles-set v) (transaction-changes tr)) doc 'formatted #:from v #:regions '())]
    [else
     (define c (transaction-changes tr))
     (define len (text-length t))
     (define mapped (decoration-set-map (md-styles-set v) c))
     ;; whole lines: a decoration sits at its line's start
     (define (lines r)
       (cons (text-line->offset t (text-offset->line t (min len (car r))))
             (text-line-end t (text-offset->line t (min len (cdr r))))))
     (define regions
       (map lines (append (md:change-report-ranges rep)
                          (for/list ([b (in-list (md:change-report-blocks rep))]) (cons (md:block-start b) (md:block-end b)))
                          (touched-lines c t))))
     (define-values (set where) (restyle mapped regions (lambda (from to) (indent-decorations doc t from to)) len #:points? #t))
     (styles set doc 'formatted #:from v #:regions where)]))

;; Whether each of tr's edits stays inside one line that holds text before and after it (new text
;; t): no line break inserted or deleted, and no line made blank or filled (a blank line that gets
;; text can join the paragraph above it, a lazy line, with no change to the block structure).
(define (edits-inside-lines? tr t)
  (define old (editor-state-text (transaction-start tr)))
  (define c (transaction-changes tr))
  (define (text-on-line? x pos)
    (define l (text-offset->line x pos))
    (regexp-match? #px"\\S" (text-ref-string x (text-line->offset x l) (text-line-end x l))))
  (for/and ([r (in-list (changes-replacements c))])
    (and (not (for/or ([ch (in-string (caddr r))]) (char=? ch #\newline)))
         (= (text-offset->line old (car r)) (text-offset->line old (cadr r)))
         (text-on-line? old (car r))
         (text-on-line? t (changes-map-pos c (car r) #:side 'before)))))

(define no-indents (decoration-set))
(define md-indents-extension
  (list md-indents-field
        (decoration-provider 'md-indents (lambda (s) (if (state-source-view? s) no-indents (md-styles-set (state-field-ref s md-indents-field)))))))
(register-engine-extension! 'markdown 'md-indents md-indents-extension #:priority 205)
;; What an update moved beyond the touched lines, so the view drops its rows there (a fence closed
;; far below: the indents of the lines it took in). A switch to or from Source changes the provider's
;; set whole: 'all, as for md-styles.
(define (md-indents-dirty old new tr)
  (define o (state-field-ref old md-indents-field))
  (define n (state-field-ref new md-indents-field))
  (cond
    [(not (eq? (state-source-view? old) (state-source-view? new))) 'all]
    [(eq? o n) '()]
    [(eqv? (md-styles-base n) (md-styles-gen o)) (md-styles-regions n)]
    [else 'all]))
;; line-layouts only: the layout looks a line's up in the set instead of gathering thousands each edit
(register-style-source! 'md-indents md-indents-dirty #:kinds '(line-layout))
