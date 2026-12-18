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

;; The Formatted marks of doc over [from, to): adjacent runs with the same spec are one mark.
(define (markdown-style-marks doc from to)
  (define runs (with-table-roles (md:style-runs doc #:start from #:end to) (table-spans doc from to)))
  ;; open text mark and open mark-style mark: (vector start end spec) or #f
  (define-values (acc t m)
    (for/fold ([acc '()] [t #f] [m #f]) ([r (in-list runs)])
      (define roles (resolved-roles r))
      (define sp (if (null? roles) '(#f . #f) (specs-of roles)))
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
             (hash-clear! spec-cache) (hash-clear! build-memo)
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

;; ---- list and quote indents --------------------------------------------------------------------
;; The Formatted view's paragraph margins (UI-DESIGN §2.2, md-style.rkt's indent-step and hang-indent,
;; as the earlier editor set them with set-paragraph-margins): every line of a block inside quotes and
;; list items is indented indent-step px per level; the line holding a list item's marker starts
;; hang-indent px further left, so the marker sits in the margin and the rows it wraps to align with
;; the text after it. One `line` decoration (view-kinds.rkt's line-layout/px) per such line, at its
;; start, in a field of their own, declared line-layouts only (view-kinds.rkt's #:kinds), which the
;; layout looks up a line at a time rather than gathering them all after every edit. Kept as the marks are: mapped through an edit, read again
;; over the lines of the change report's ranges and blocks (each block's "paragraph layout (margins,
;; kind, depth, marker)", rackmac-markdown's parser.rkt). Nothing in Markdown Source.
(define indent-step 24)
(define hang-indent 16)

;; The indents of the lines that start in [from, to], of doc over text t. Blocks are matched by the
;; whole lines from the one holding `from` to the one holding `to` (a region may end at a line's start,
;; before the block on that line starts).
(define (indent-decorations doc t from to)
  (define line-from (text-line->offset t (text-offset->line t from)))
  (define line-to (text-line-end t (text-offset->line t to)))
  (define (meets? b) (and (<= (md:block-start b) line-to) (>= (md:block-end b) line-from)))
  (define acc '())
  (define (line! pos indent hang)
    (when (<= from pos to) (set! acc (cons (decoration-line pos (line-layout/px indent hang 'left)) acc))))
  ;; a leaf at depth d (quotes and items around it); item: the list item it is the first block of, or #f
  (define (leaf! b depth item)
    (when (> depth 0)
      (define left (* indent-step depth))
      (define l0 (text-offset->line t (md:block-start b)))
      (define marker-line (and item (text-offset->line t (md:block-start item))))
      (for ([l (in-range (max l0 (text-offset->line t from)) (add1 (min (text-offset->line t (md:block-end b)) (text-offset->line t to))))])
        (if (eqv? l marker-line)
            (line! (text-line->offset t l) (max 0 (- left hang-indent)) hang-indent)
            (line! (text-line->offset t l) left 0)))))
  (let walk ([bs (md:document-children doc)] [depth 0] [item #f])
    (for ([b (in-list bs)] [i (in-naturals)] #:when (meets? b))
      (define first-of (and (= i 0) item))
      (cond
        [(md:block-quote? b) (walk (md:block-quote-children b) (add1 depth) #f)]
        [(md:list-block? b) (walk (md:list-block-children b) depth #f)]
        [(md:list-item? b)
         (if (null? (md:list-item-children b))
             (leaf! b (add1 depth) b)             ; an empty item: its marker hangs as any item's
             (walk (md:list-item-children b) (add1 depth) b))]
        [else (leaf! b depth first-of)])))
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
