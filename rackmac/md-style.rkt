#lang racket/base
;; The Formatted view of a Markdown note (#268, docs/UI-DESIGN.md §2.2) and its region restyle
;; (#266, §5.3). Each Markdown document keeps one parser from rackmac-markdown; every edit becomes
;; a `parser-reparse!`, and only the change report's ranges and changed blocks are restyled, so a
;; keystroke in a long note costs a few milliseconds and styles other sources put elsewhere (find
;; highlights) survive. The whole document is restyled only by `render-markdown!` (the Language's
;; highlighter: on open, on Language change, on theme and zoom changes).
;;
;; Styling never changes the text: markup characters stay, drawn small in `text-2`. It runs in
;; edit sequences that are not undoable, and restores the modified flag, as highlight.rkt does.
;;
;; Styles. Each run's role stack (outermost first) folds into one set of effects (size factor,
;; weight, slant, face, colors, underline); that becomes one delta style derived from the
;; document's base style ("Prose"), so zoom (which changes "Standard", and through it "Prose")
;; re-sizes every note style at once. The single-role styles are named in the shared style list
;; ("Heading 1" .. "Heading 6", "Markup", ...). Join styles are avoided on purpose: snip-lib's
;; join update (racket/snip/private/style.rkt, s-update) stores the transparent-text flag on the
;; shift style instead of the join, so every joined style painted a white text background.
(require racket/class racket/gui/base racket/list
         "markdown-lib.rkt" "theme.rkt" "hook.rkt" "md-heading-state.rkt" "doc-style.rkt"
         (rename-in "ui/tokens.rkt" [token color-token]))
(provide render-markdown! markdown-edit! markdown-flush!
         markdown-parser-document markdown-style-for reset-paragraph-margins!
         note-style-names indent-step hang-indent)

;; ---- styles ---------------------------------------------------------------------------------

;; What a role does to the text, as UI-DESIGN §2.2 describes. `size` multiplies the size so far.
(struct fx (size bold? italic? face fg bg underline) #:transparent)
(define plain (fx 1.0 #f #f #f #f #f #f))

;; Heading sizes, the code size and the named styles come from the document style sheet (doc-style.rkt),
;; shared with the Docling view; when it changes, the cached styles below are dropped.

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
    ;; a heading keyword (#294, md-heading-state.rkt): bold in the state's color, or bold alone
    ;; for a word the configured list no longer recognizes
    [(keyword-open) (with #:bold #t #:fg 'error)]
    [(keyword-waiting) (with #:bold #t #:fg 'warning)]
    [(keyword-done) (with #:bold #t #:fg 'success)]
    [(keyword) (with #:bold #t)]
    [(emph) (with #:italic #t)]
    ;; code: the mono face a little smaller than the serif around it (a multiplier, since
    ;; size-add cannot be negative), on the sunk paper
    [(code code-block) (with #:size (document-style-size 'code) #:face 'mono #:bg 'line-highlight)]
    [(front-matter) (with #:size (document-style-size 'code) #:face 'mono #:fg 'text-2)]
    ;; a pipe table (UI-DESIGN §2.2): the mono face at the code size, so the columns that Tab
    ;; aligns with spaces (md-tables.rkt) line up; stack->fx keeps every character in it that size
    [(table) (with #:size (document-style-size 'code) #:face 'mono)]
    [(link wiki-link image) (with #:fg 'accent #:underline 'on)]
    [(tag) (with #:fg 'accent)]
    [(quote html task-done) (with #:fg 'text-2)]
    [(task-cancelled) (with #:fg 'text-disabled)]
    [else f]))                ; link-dest, date: markup only; strike: painted (md-strike.rkt)

;; In a table every character keeps the table's size: the pipes and delimiter row are markup,
;; which is drawn smaller elsewhere, and a code span is a little smaller again; either would
;; make a column narrower than the spaces that align it.
(define (stack->fx roles)
  (define f (for/fold ([f plain]) ([r (in-list roles)]) (apply-role f r)))
  (if (memq 'table roles)
      (struct-copy fx f [size (fx-size (apply-role plain 'table))])
      f))

(define (fx->delta f)
  (define d (make-object style-delta%))
  (unless (= (fx-size f) 1.0) (send d set-size-mult (fx-size f)))
  (when (fx-bold? f) (send d set-weight-on 'bold))
  (when (fx-italic? f) (send d set-style-on 'italic))
  (when (eq? (fx-face f) 'mono) (send d set-delta-face mono-face 'modern))
  (when (fx-fg f) (send d set-delta-foreground (color-token (fx-fg f))))
  ;; Text backing is said explicitly both ways: a join does not carry the base style's
  ;; transparent backing over, and an opaque one paints the (white) default background.
  (cond
    [(fx-bg f) (send d set-delta-background (color-token (fx-bg f)))
               (send d set-transparent-text-backing-off #t)]
    [else (send d set-transparent-text-backing-on #t)])
  (case (fx-underline f)
    [(on) (send d set-underlined-on #t)]
    [(off) (send d set-underlined-off #t)]
    [else (void)])
  d)

;; The named single-role styles ("Heading 1", "Markup", ...; doc-style.rkt's note-style-names), each
;; derived from "Prose". The theme's colors are in their deltas, which are reset when the theme changes.
(define named-theme #f)
(define (refresh-named-styles!)
  (unless (eq? named-theme (current-theme-name))
    (set! named-theme (current-theme-name))
    (define prose (send editor-style-list find-named-style "Prose"))
    (for ([e (in-list note-style-names)])
      (define d (fx->delta (stack->fx (cdr e))))
      (define named (send editor-style-list find-named-style (car e)))
      (if named
          (send named set-delta d)
          (send editor-style-list new-named-style (car e)
                (send editor-style-list find-or-create-style prose d))))))

;; (theme base-name . roles) -> style%. Cached per theme: a theme change re-renders every
;; document (appearance.rkt), which then picks up the new colors.
(define style-cache (make-hash))
(add-hook! 'document-styles-changed (lambda () (set! named-theme #f) (hash-clear! style-cache)))
(define (markdown-style-for base-name roles)
  (refresh-named-styles!)          ; the named styles are shared by every theme's cache entries
  (hash-ref! style-cache (list* (current-theme-name) base-name roles)
             (lambda ()
               (define base (send editor-style-list find-named-style base-name))
               (define named (and (equal? base-name "Prose") (pair? roles) (null? (cdr roles))
                                  (for/first ([e (in-list note-style-names)] #:when (eq? (cadr e) (car roles)))
                                    (send editor-style-list find-named-style (car e)))))
               (cond
                 [(null? roles) base]
                 [named named]
                 [else (send editor-style-list find-or-create-style base (fx->delta (stack->fx roles)))]))))

;; ---- per-document state ---------------------------------------------------------------------

;; parser: the document's parser, or #f until the first full render.
;; pending: #f; 'full (restyle everything next); or the edits since the last restyle merged into
;;   one, as the vector #(start old-end new-end): the parsed text's [start, old-end) is now
;;   [start, new-end).
(struct state ([parser #:mutable] [pending #:mutable]))
(define states (make-weak-hasheq))
(define (state-of b) (hash-ref! states b (lambda () (state #f #f))))

(define (markdown-parser-document b)
  (define st (hash-ref states b #f))
  (and st (state-parser st) (parser-document (state-parser st))))

;; ---- full render ----------------------------------------------------------------------------

;; The Language's highlighter: parse the whole document and style all of it.
(define (render-markdown! b)
  (define st (state-of b))
  (define p (make-parser #:extensions all-extensions))
  (set-state-parser! st p)
  (set-state-pending! st #f)
  (define doc (parser-parse! p (send b document-text #:keep-positions? #t)))
  (with-styling b
    (lambda ()
      (define base-name (send b default-style-name))
      (send b change-style (send editor-style-list find-named-style base-name) 0 'end)
      (apply-runs! b (with-table-roles (style-runs doc) (table-spans doc)) base-name #:skip-base? #t)
      (apply-margins! b doc 0 (send b last-position))))
  (run-hook 'document-restyled b 0 (send b last-position)))

;; ---- region restyle -------------------------------------------------------------------------

;; Called by buffer% after each insert or delete: [start, old-end) became `new-len` characters.
;; Inside an edit sequence (Replace All, Undo, loading) the edits are merged and restyled once
;; when it ends (`markdown-flush!`); otherwise at once, so the typed character is styled before
;; it is drawn.
(define (markdown-edit! b start old-end new-len)
  (define st (state-of b))
  (cond
    [(send b large?) (set-state-parser! st #f) (set-state-pending! st #f)]
    [(not (state-parser st)) (set-state-pending! st 'full)   ; shrank below the large-file guard
                             (unless (send b in-edit-sequence?) (markdown-flush! b))]
    [else
     (define new-end (+ start new-len))
     (define pend (state-pending st))
     (set-state-pending! st
       (if pend
           ;; pending: parsed text's [ps, poe) is now [ps, pne); this edit is on the current text
           (let* ([ps (vector-ref pend 0)] [poe (vector-ref pend 1)] [pne (vector-ref pend 2)]
                  [lo (min ps start)] [hi (max pne old-end)])
             (vector lo (+ hi (- poe pne)) (+ hi (- new-end old-end))))
           (vector start old-end new-end)))
     (unless (send b in-edit-sequence?) (markdown-flush! b))]))

(define (markdown-flush! b)
  (define st (hash-ref states b #f))
  (define pend (and st (state-pending st)))
  (cond
   [(eq? pend 'full) (set-state-pending! st #f) (unless (send b large?) (render-markdown! b))]
   [pend
    (set-state-pending! st #f)
    (define p (state-parser st))
    (define old (document-text (parser-document p)))
    (define-values (s oe ne) (values (vector-ref pend 0) (vector-ref pend 1) (vector-ref pend 2)))
    (define inserted (send b document-text s ne #:keep-positions? #t))
    (define text (string-append (substring old 0 s) inserted (substring old oe)))
    (cond
      [(not (= (string-length text) (send b last-position))) (render-markdown! b)]
      [else
       (define-values (doc report)
         (with-handlers ([exn:fail? (lambda (e) (values #f #f))])
           (parser-reparse! p text (edit s oe inserted))))
       (if doc (restyle-report! b doc report) (render-markdown! b))])]
   [else (void)]))

;; The union of the report's ranges and its changed blocks, as sorted disjoint (start . end).
(define (report-regions report)
  (define spans (append (change-report-ranges report)
                        (for/list ([blk (in-list (change-report-blocks report))])
                          (cons (block-start blk) (block-end blk)))))
  (let loop ([xs (sort spans < #:key car)] [acc '()])
    (cond
      [(null? xs) (reverse acc)]
      [(and (pair? acc) (<= (car (car xs)) (cdr (car acc))))
       (loop (cdr xs) (cons (cons (car (car acc)) (max (cdr (car acc)) (cdr (car xs)))) (cdr acc)))]
      [else (loop (cdr xs) (cons (car xs) acc))])))

(define (restyle-report! b doc report)
  (define base-name (send b default-style-name))
  (define last (send b last-position))
  (define regions
    (for/list ([r (in-list (report-regions report))])
      (cons (min last (car r)) (min last (cdr r)))))
  (define tables (table-spans doc))
  (with-styling b
    (lambda ()
      (for ([r (in-list regions)])
        (apply-runs! b (with-table-roles (style-runs doc #:start (car r) #:end (cdr r)) tables) base-name)
        (apply-margins! b doc (car r) (cdr r)))))
  (for ([r (in-list regions)]) (run-hook 'document-restyled b (car r) (cdr r))))

;; ---- applying styles and paragraph layout ---------------------------------------------------

(define (with-styling b proc)
  (define was-modified? (send b is-modified?))
  (send b begin-edit-sequence #f #f)
  (proc)
  (send b end-edit-sequence)
  ;; only when styling changed it: buffer% announces every set-modified
  (unless (eq? was-modified? (send b is-modified?)) (send b set-modified was-modified?)))

;; A keyword run's plain `keyword` role (style-runs' whole vocabulary, shared with the HTML
;; exporter) becomes a state-specific one here, from the run's node -- the state-keyword whose
;; word it draws (runs.rkt) -- so `apply-role` can color it without rackmac-markdown knowing
;; about this app's settings (#294, md-heading-state.rkt).
(define (resolved-roles r)
  (define roles (run-roles r))
  (if (memq 'keyword roles)
      (for/list ([role (in-list roles)])
        (if (eq? role 'keyword) (heading-keyword-style-role (run-node r)) role))
      roles))

;; One change-style per stretch of runs that resolve to the same style. After a reset to the
;; base style, runs without roles need nothing.
;; Pipe tables have no role of their own in style-runs (rackmac-markdown's vocabulary is shared
;; with the HTML exporter and the engine's mark styles), so here every run inside a table block
;; gets an outermost 'table role, split where a run crosses a table's edge.
(define (table-spans doc)
  (for/list ([l (in-list (block-layouts doc))] #:when (eq? (layout-kind l) 'table))
    (cons (layout-start l) (layout-end l))))

(define (with-table-roles runs spans)
  (if (null? spans)
      runs
      (let loop ([rs runs] [spans spans] [acc '()])
        (cond
          [(null? rs) (reverse acc)]
          [else
           (define r (car rs))
           (define s (run-start r)) (define e (run-end r))
           (define spans* (let skip ([sp spans]) (if (and (pair? sp) (<= (cdr (car sp)) s)) (skip (cdr sp)) sp)))
           (cond
             [(or (null? spans*) (<= e (car (car spans*)))) (loop (cdr rs) spans* (cons r acc))]
             [else
              (define ts (car (car spans*))) (define te (cdr (car spans*)))
              (cond
                [(< s ts)          ; the part before the table, then the rest
                 (loop (list* (run s ts (run-roles r) (run-node r)) (run ts e (run-roles r) (run-node r)) (cdr rs))
                       spans* acc)]
                [(> e te)          ; the part inside, then the rest after it
                 (loop (list* (run s te (run-roles r) (run-node r)) (run te e (run-roles r) (run-node r)) (cdr rs))
                       spans* acc)]
                [else (loop (cdr rs) spans* (cons (run s e (cons 'table (run-roles r)) (run-node r)) acc))])])]))))

(define (apply-runs! b runs base-name #:skip-base? [skip-base? #f])
  (define base (send editor-style-list find-named-style base-name))
  (let loop ([rs runs] [cur #f] [from 0] [to 0])
    (define (flush!)
      (when (and cur (< from to) (not (and skip-base? (eq? cur base))))
        (send b change-style cur from to)))
    (cond
      [(null? rs) (flush!)]
      [else
       (define r (car rs))
       (define st (markdown-style-for base-name (resolved-roles r)))
       (if (and (eq? st cur) (= (run-start r) to))
           (loop (cdr rs) cur from (run-end r))
           (begin (flush!) (loop (cdr rs) st (run-start r) (run-end r))))])))

;; Paragraph margins (UI-DESIGN §2.2): quotes and list items are indented `indent-step` per level;
;; an item's first line hangs `hang-indent` to the left, so its marker sits in the margin and
;; wrapped lines align with the text after it.
(define indent-step 24)
(define hang-indent 16)

(define (apply-margins! b doc start end)
  (define p0 (send b position-paragraph start))
  (define p1 (send b position-paragraph end))
  ;; Layouts are disjoint and in order, like the paragraphs, so one pass pairs them up.
  (define layouts
    (for/list ([l (in-list (block-layouts doc))]
               #:when (and (<= (layout-start l) end) (>= (layout-end l) start) (> (layout-depth l) 0)))
      l))
  (for/fold ([ls layouts]) ([para (in-range p0 (add1 p1))])
    (define ps (send b paragraph-start-position para))
    (define pe (send b paragraph-end-position para))
    (define rest (let skip ([ls ls]) (if (and (pair? ls) (< (layout-end (car ls)) ps)) (skip (cdr ls)) ls)))
    (define l (and (pair? rest) (<= (layout-start (car rest)) pe) (car rest)))
    (cond
      [(not l) (set-margins! b para 0 0)]
      [else
       (define left (* indent-step (layout-depth l)))
       (define first-left (if (item-first-line? b doc l para) (max 0 (- left hang-indent)) left))
       (set-margins! b para first-left left)])
    rest))

;; text% (mline.rkt) sometimes cannot find the last paragraph once a paragraph before it wraps
;; (its paragraph search runs off the end of the line tree and lands on a wrapped line, which
;; has no paragraph), and set-paragraph-margins then raises. Seen with the empty paragraph after
;; the last newline, which has nothing to indent; skipped rather than breaking the render.
(define (set-margins! b para first-left left)
  (with-handlers ([exn:fail:contract? void])
    (send b set-paragraph-margins para first-left left 0)))

;; Does paragraph `para` hold the marker of the list item that `l` (a leaf) begins?
(define (item-first-line? b doc l para)
  (and (> (layout-list-level l) 0)
       (> (layout-start l) 0)
       (= para (send b position-paragraph (layout-start l)))
       (let ([item (block-at doc (sub1 (layout-start l)))])
         (and (list-item? item)
              (= para (send b position-paragraph (block-start item)))))))

;; Leaving the Formatted view (another Language): no indents.
(define (reset-paragraph-margins! b)
  (define was-modified? (send b is-modified?))
  (send b begin-edit-sequence #f #f)
  (for ([para (in-range (add1 (send b last-paragraph)))])
    (set-margins! b para 0 0))
  (send b end-edit-sequence)
  (send b set-modified was-modified?))
