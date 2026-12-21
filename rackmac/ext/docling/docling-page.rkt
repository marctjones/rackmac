#lang racket/base
;; A Docling page in the engine (F5+F5b, the old 2026-12-13 plan "Finishing the engine"; docs/DOCLING-MODE-DESIGN.md):
;; what text%'s snips held, as an editor-state field. Pure: no GUI (the drawing is docling-kinds.rkt).
;;
;; The page's text is the rendering (docling-view.rkt): one line per paragraph, each starting with a
;; placeholder character (U+FFFC) that stands for its item head; a space between two runs of a paragraph
;; (a join); U+FFFC for a line break inside an item's text; a table's or a key-value region's cells
;; (rows joined by U+2028, so the block is one line); U+FFFC for a picture. What each of those carries is
;; a *unit*, kept in this field as a `mark` decoration over its characters, whose spec is the unit:
;;
;;   (dl-head info pic-text?)  the paragraph's head: info an `hd` (its kind, block, label, depth, first
;;                             run, place); pic-text? when the block is text found inside a picture
;;   (dl-join run)             the space before `run`, which it carries
;;   (dl-break ch)             a line break inside the item's text (#\newline or #\return)
;;   (dl-float spec)           a table, picture or key-value region: spec is the replace decoration's
;;
;; The field maps the units through every edit (a unit whose characters are deleted goes), and Undo and
;; Redo put back the units the history step had: the field keeps the units at each history node it has
;; seen (`snaps`), and a transaction that moves the history to a node it knows takes that node's units.
;; So a structure command, which rewrites heads, is one undo step like text%'s edit sequence was.
;;
;; From the units and the text the field derives, line by line, what the view draws: the head's list
;; marker (a `replace` of kind 'dl-head), the runs' styles (`text-style` and `mark-style` marks), the
;; breaks (kind 'dl-break), the floats (their replace kinds), the space above each paragraph and the
;; Structure label (`line-style`), and the list indent and alignment (`line-layout`). An edit derives
;; again only the lines it touched and the line after each (whose space above depends on it).
;;
;; Edits: a transaction from the view or a command that carries no effect of this field may only
;; change the text of a text paragraph, after its head, inside its line, without deleting a unit other
;; than a break (the text% Language's edit guard, docling-edit.rkt). The page's own edits (rendering,
;; the structure commands) carry `page-effect` and always apply; Undo and Redo always apply.
(require racket/list racket/string "../../text-lib.rkt" "../../text-engine/view-kinds.rkt" "../../text-engine/mark-style.rkt" "../../text-engine/engine-extensions.rkt"
         (only-in "../../text-engine/role-styles.rkt" plain-fx apply-role fx->text-style fx->mark-style
                  fx fx-size fx-bold? fx-italic? fx-face fx-fg fx-bg fx-underline)
         "model/model.rkt"
         (only-in "../../hook.rkt" add-hook!)
         (only-in "../../text-engine/live-docs.rkt" each-live-doc!)
         (only-in "../../doc-style.rkt" document-style document-style-size space-before-lines
                  doc-style-size doc-style-italic? doc-style-fg))
(provide (struct-out hd) (struct-out dl-head) (struct-out dl-join) (struct-out dl-break) (struct-out dl-float)
         (struct-out dlopts) default-opts
         head-char break-char row-char
         head-glyph marker-text office-name words-of list-indent-lines
         docling-page-field page-effect state-has-page? state-page-units state-page-opts
         units-on-line state-units-list state-units-gen
         set-docling-head-delete-handler!)

;; ---- the units --------------------------------------------------------------------------------------

;; kind: 'text, 'table, 'picture, 'other, or 'divider (a page line, which the page shows but the file
;; holds as provenance). block: the block as read, its runs set aside (#f for a divider). label: its
;; Docling label. depth: list nesting. run0: the first run as read (formatting, link, item), or #f when
;; the block had no runs. place: where the tree puts a block the structure commands made or changed
;; (docling/sync.rkt `place`), or #f.
(struct hd (kind block label depth run0 place) #:transparent)
(struct dl-head (info pic-text?) #:transparent)
(struct dl-join (run) #:transparent)
(struct dl-break (ch) #:transparent)
(struct dl-float (spec) #:transparent)

(define head-char (integer->char #xFFFC))
(define break-char (integer->char #xFFFC))
(define row-char (integer->char #x2028))      ; between a table's rows in its line

;; labels?: Structure is on (each paragraph named in the margin). marks: Check Conversion's marked
;; blocks, a hash from a block reference to #t.
(struct dlopts (labels? marks) #:transparent)
(define default-opts (dlopts #f (hash)))

;; ---- names and markers (the Paragraph menu's office names, §11.2) ----------------------------------

(define (words-of label)
  (string-join (for/list ([w (in-list (string-split label "_"))])
                 (if (string=? w "") w (string-append (string-upcase (substring w 0 1)) (substring w 1))))
               " "))

;; The name of a block as a person calls it. pic-text?: text found inside a picture.
(define (office-name kind label blk pic-text? [empty? #f])
  (case kind
    [(divider) #f]
    [(table) "Table"]
    [(picture) "Picture"]
    [(other) (case label
               [("key_value_region" "key_value_area") "Key-Value Region"]
               [("form_area" "field_region") "Form"]
               [else (words-of label)])]
    [else
     (cond
       [pic-text? "Text in Picture"]
       [else
        (case label
          [("title") "Title"]
          [("section_header") (format "Heading ~a" (min 6 (or (and blk (block-level blk)) 1)))]
          [("text" "paragraph")
           (cond [(and blk (member (block-layer blk) '("furniture" "background"))) "Furniture"]
                 [empty? "Text (empty)"]
                 [else "Text"])]
          [("list_item") "List Item"]
          [("checkbox_selected" "checkbox_unselected") "Checkbox"]
          [else (words-of label)])])]))

;; A list item's marker as the reader sees it: as stored; an unnumbered item with no marker (Docling's
;; Word reader leaves bullets empty) shows a bullet, which is not in the file.
(define (marker-text b)
  (define m (block-marker b))
  (cond [(and m (not (string=? m ""))) m]
        [(block-enumerated b) "#."]
        [else "•"]))

;; What the head draws before the text.
(define (head-glyph i)
  (define b (hd-block i))
  (cond
    [(not (and b (eq? (hd-kind i) 'text))) ""]
    [(equal? (hd-label i) "list_item") (string-append (marker-text b) " ")]
    [(equal? (hd-label i) "checkbox_selected") "☑ "]
    [(equal? (hd-label i) "checkbox_unselected") "☐ "]
    [else ""]))

;; A list level's indent, in body line heights (24 px at the default size, as text% had it).
(define list-indent-lines 1.15)

;; ---- styles: roles, as the text% view named them ----------------------------------------------------

(define (heading-role b)
  (case (block-label b)
    [("title") 'heading-1]
    [("section_header") (string->symbol (format "heading-~a" (min 6 (add1 (or (block-level b) 1)))))]
    [else #f]))

(define (block-roles b)
  (append
   (cond [(heading-role b) => list] [else '()])
   (case (block-label b)
     [("code") '(code-block)]
     [("formula") '(code docling-formula)]
     [("caption") '(docling-caption)]
     [("footnote") '(docling-footnote)]
     [("page_header" "page_footer") '(docling-furniture)]
     [else '()])
   (if (member (block-layer b) '("furniture" "background")) '(docling-dim) '())))

(define (run-roles r)
  (append (if (run-bold r) '(strong) '())
          (if (run-italic r) '(emph) '())
          (if (run-underline r) '(docling-underline) '())
          (if (run-strike r) '(docling-strike) '())
          (case (run-script r) [(super) '(docling-super)] [(sub) '(docling-sub)] [else '()])
          (if (run-link r) '(link) '())))

(define md-roles '(heading-1 heading-2 heading-3 heading-4 heading-5 heading-6 strong emph code code-block link))
(define own-sheet-roles '((docling-caption . caption) (docling-footnote . footnote) (docling-furniture . furniture)
                          (docling-divider . page-number)))

;; The roles folded, as the text% view's style-for did: Markdown's roles through md-engine-styles.rkt's
;; fold, then this view's own (the style sheet's sizes, slants and inks; dim; underline; the scripts,
;; drawn smaller, and raised or lowered by roles-style).
(define (roles->fx roles)
  (define f0 (for/fold ([f plain-fx]) ([r (in-list roles)] #:when (memq r md-roles)) (apply-role f r)))
  (define sheet (for/list ([r (in-list roles)] #:when (assq r own-sheet-roles)) (document-style (cdr (assq r own-sheet-roles)))))
  (define script? (or (memq 'docling-super roles) (memq 'docling-sub roles)))
  (define size (for/fold ([m (* (fx-size f0) (if script? (document-style-size 'script) 1.0))]) ([st (in-list sheet)])
                 (* m (doc-style-size st))))
  (define italic? (or (fx-italic? f0) (and (memq 'docling-formula roles) #t) (ormap doc-style-italic? sheet)))
  (define fg (or (and (memq 'docling-dim roles) 'text-2) (for/or ([st (in-list sheet)]) (doc-style-fg st)) (fx-fg f0)))
  (define underline (cond [(memq 'docling-strike roles) 'strike]
                          [(memq 'docling-underline roles) 'on]
                          [else (fx-underline f0)]))
  (fx size (fx-bold? f0) italic? (fx-face f0) fg (fx-bg f0) underline))

(define fx-cache (make-hash))
;; the style sheet changed (doc-style.rkt's set-document-style!): roles fold again, and every open page
;; derives its decorations again (#579), as an open note is restyled (md-engine-styles.rkt). Not an
;; edit: no text changes, no undo step. One hook, in this order, since same-priority hooks run newest first.
(add-hook! 'document-styles-changed
           (lambda _
             (hash-clear! fx-cache)
             (each-live-doc!
              (lambda (s dispatch!)
                (when (state-has-page? s)
                  (dispatch! (make-transaction s #:effects (list (effect page-effect (list 'restyle))))))))))
;; mark-from: where a mark style (underline, strike, a wash) starts, when not at `from`: a run's join
;; (the space before it) takes the run's text style but is not underlined, as Word draws it.
(define (role-marks from to roles #:mark-from [mark-from from])
  (cond
    [(>= from to) '()]
    [else
     (define f (hash-ref! fx-cache roles (lambda () (roles->fx roles))))
     (define ts (roles-style roles f))
     (define ms (fx->mark-style f))
     (append (if ts (list (decoration-mark from to ts)) '())
             (if (and ms (< mark-from to)) (list (decoration-mark mark-from to ms)) '()))]))
(define (roles-text-style roles)
  (roles-style roles (hash-ref! fx-cache roles (lambda () (roles->fx roles)))))
;; The text-style of folded roles: the fx's, raised or lowered off the baseline for a superscript or a
;; subscript (#578), as a word processor draws them.
(define (roles-style roles f)
  (define ts (fx->text-style f))
  (define shift (cond [(memq 'docling-super roles) super-shift] [(memq 'docling-sub roles) sub-shift] [else #f]))
  (if (and ts shift)
      (shifted-style (text-style-size ts) (text-style-bold? ts) (text-style-italic? ts) (text-style-face ts) (text-style-color ts) shift)
      ts))

;; ---- spacing (docs/DOCLING-MODE-DESIGN.md §11.2, decision R6) ----------------------------------------

(define (space-role i)
  (case (hd-kind i)
    [(divider) 'divider]
    [(table picture other) 'float]
    [else
     (case (hd-label i)
       [("title") 'title]
       [("section_header") (case (or (block-level (hd-block i)) 1) [(1) 'heading-1] [(2) 'heading-2] [else 'heading-3])]
       [("list_item" "checkbox_selected" "checkbox_unselected") 'list]
       [("caption") 'caption]
       [else 'body])]))

;; Lines of space above a paragraph of role `cur` after one of role `prev` (#f: the first paragraph).
(define (space-lines prev cur)
  (define after-heading? (memq prev '(title heading-1 heading-2 heading-3)))
  (cond
    [(not prev) 0]
    [(eq? cur 'title) (space-before-lines 'heading-1)]       ; a Title is drawn as a note's heading 1
    [(eq? cur 'heading-1) (space-before-lines 'heading-2)]   ; a Docling Heading n as a note's heading n+1
    [(eq? cur 'heading-2) (space-before-lines 'heading-3)]
    [(eq? cur 'heading-3) (space-before-lines 'heading-4)]
    [(eq? cur 'caption) (space-before-lines 'caption)]
    [(and (eq? cur 'list) (eq? prev 'list)) 0]
    [after-heading? (space-before-lines 'under-heading)]
    [(eq? cur 'list) (space-before-lines 'list)]
    [else (space-before-lines 'body)]))

;; ---- one line's decorations -------------------------------------------------------------------------

;; The units on the line [ls, le], as a sorted list of decorations.
(define (units-on-line units ls le)
  (sort (for/list ([d (in-list (decorations-in units ls (max (add1 le) (add1 ls))))]
                   #:when (and (<= ls (decoration-from d)) (< (decoration-from d) (max le (add1 ls)))))
          d)
        < #:key decoration-from))

(define (head-at units ls le)
  (for/first ([d (in-list (decorations-in units ls (add1 ls)))]
              #:when (and (= (decoration-from d) ls) (dl-head? (decoration-spec d))))
    (decoration-spec d)))

;; The paragraph's own roles: its block's, dimmed for a placeholder ("[picture]") and a page line.
(define (paragraph-roles i float?)
  (define blk (hd-block i))
  (case (hd-kind i)
    [(text) (block-roles blk)]
    [(table picture other) (if float? (block-roles blk) (append '(docling-dim) (block-roles blk)))]
    [(divider) '(docling-divider)]
    [else '()]))

(define (line-decos t units ls le prev opts)
  (define us (units-on-line units ls le))
  (define head (and (pair? us) (= (decoration-from (car us)) ls) (dl-head? (decoration-spec (car us)))
                    (decoration-spec (car us))))
  (cond
    [(not head) '()]
    [else
     (define i (dl-head-info head))
     (define kind (hd-kind i))
     (define glyph (head-glyph i))
     (define float (for/first ([d (in-list us)] #:when (dl-float? (decoration-spec d))) d))
     (define roles (paragraph-roles i (and float #t)))
     (define text-marks
       (case kind
         [(text)
          ;; run by run: the head with the first run, each join with the run it introduces
          (define joins (for/list ([d (in-list us)] #:when (dl-join? (decoration-spec d))) d))
          (let loop ([start (add1 ls)] [r (hd-run0 i)] [js joins] [acc '()] [joined? #f])
            (define end (if (null? js) le (decoration-from (car js))))
            (define marks (role-marks start end (append roles (if r (run-roles r) '()))
                                      #:mark-from (if joined? (add1 start) start)))
            (if (null? js)
                (append* (reverse (cons marks acc)))
                (loop end (dl-join-run (decoration-spec (car js))) (cdr js) (cons marks acc) #t)))]
         [else (role-marks (add1 ls) le roles)]))
     (define first-ts (roles-text-style (append roles (if (and (eq? kind 'text) (hd-run0 i)) (run-roles (hd-run0 i)) '()))))
     (define empty-text? (and (eq? kind 'text) (= le (add1 ls))))
     (define name (and (dlopts-labels? opts) (office-name kind (hd-label i) (hd-block i) (dl-head-pic-text? head) empty-text?)))
     (define marked? (and name (hd-block i) (hash-ref (dlopts-marks opts) (block-ref (hd-block i)) #f)))
     (define above (if prev (space-lines (space-role (dl-head-info prev)) (space-role i)) 0))
     (define depth (hd-depth i))
     (define align (case kind [(picture) 'center] [else 'left]))
     ;; a float (a picture, a table) right after the head: one replace from the head through it, with
     ;; the float's spec, since layout joins replaced ranges that touch and keeps the first one's spec
     (define float-at-head? (and float (= (decoration-from float) (add1 ls))))
     (append
      (if float-at-head?
          '()
          (list (decoration-replace ls (add1 ls)
                                    (if (eq? kind 'divider)
                                        ;; a page break (§11.3): a thin rule up to the page number at the right
                                        (vector 'dl-rule (text-ref-string t (add1 ls) le) first-ts)
                                        (vector 'dl-head glyph first-ts)))))
      text-marks
      (for/list ([d (in-list us)] #:when (dl-break? (decoration-spec d)))
        (decoration-replace (decoration-from d) (decoration-to d) (vector 'dl-break (dl-break-ch (decoration-spec d)) first-ts)))
      (if float (list (decoration-replace (if float-at-head? ls (decoration-from float)) (decoration-to float) (dl-float-spec (decoration-spec float)))) '())
      (if (or (> above 0) name)
          (list (decoration-line ls (line-style above (and name (if marked? (string-append "● " name) name)) (and marked? 'warning))))
          '())
      (if (or (> depth 0) (not (string=? glyph "")) (not (eq? align 'left)))
          (list (decoration-line ls (line-layout (* depth list-indent-lines) (if (string=? glyph "") 0 'first) align)))
          '()))]))

;; ---- the field --------------------------------------------------------------------------------------

;; units: the units (marks whose spec is a unit). deco: what the view draws. snaps: history node ->
;; units. opts: a dlopts. gen: a count that changes whenever the units do other than move with the text
;; (a reset, units added, undo or redo to another node), so a reader that only cares which units there
;; are (the comments on the heads) can skip a keystroke.
(struct pg (units deco snaps opts gen))

;; (list 'reset units opts)   the page rendered again: units, a list of (list from to unit) in the new
;;                            text's coordinates; opts a dlopts or #f for the same
;; (list 'add units)          units added after the edit (the page's own edits: the rendering of the
;;                            paragraphs a command replaced, a join swapped for a run that changed)
;; (list 'opts opts)          Structure on or off, Check Conversion's marks: no text changes
;; (list 'restyle)            the style sheet changed: every line's decorations derived again, the units kept
(define page-effect (effect-type 'docling-page))

(define (units->set us)
  (for/fold ([s (decoration-set)]) ([u (in-list us)])
    (decoration-set-add s (decoration-mark (car u) (cadr u) (caddr u)))))

(define (line-of t pos) (text-offset->line t (max 0 (min pos (text-length t)))))

(define (derive-all t units opts)
  (define n (text-line-count t))
  (let loop ([l 1] [prev #f] [acc '()])
    (cond
      [(> l n) (for/fold ([s (decoration-set)]) ([d (in-list acc)]) (decoration-set-add s d))]
      [else
       (define ls (text-line->offset t l))
       (define le (text-line-end t l))
       (define ds (line-decos t units ls le prev opts))
       (loop (add1 l) (head-at units ls le) (append ds acc))])))

;; The decorations of lines l0..l1 (from 1), each line's from its own units and the head above it.
(define (derive-lines t units opts l0 l1)
  (for*/list ([l (in-range l0 (add1 l1))]
              [d (in-list (let* ([ls (text-line->offset t l)] [le (text-line-end t l)]
                                 [prev (and (> l 1) (let ([ps (text-line->offset t (sub1 l))])
                                                      (head-at units ps (text-line-end t (sub1 l)))))])
                            (line-decos t units ls le prev opts)))])
    d))

(define (decoration<? a b)
  (or (< (decoration-from a) (decoration-from b))
      (and (= (decoration-from a) (decoration-from b))
           (or (< (decoration-to a) (decoration-to b))
               (and (= (decoration-to a) (decoration-to b))
                    (string<? (format "~s" (decoration-spec a)) (format "~s" (decoration-spec b))))))))

(define (history-node s)
  (with-handlers ([exn:fail? (lambda (e) #f)]) (history-current (state-history s))))

(define (update v tr s)
  (define t (editor-state-text s))
  (define effs (for/list ([e (in-list (transaction-effects tr))] #:when (effect-of? e page-effect)) (effect-value e)))
  (define c (transaction-changes tr))
  (define node (history-node s))
  (define kept-out? (eq? (transaction-annotation tr add-to-history-annotation #t) #f))
  (define reset (for/last ([e (in-list effs)] #:when (eq? (car e) 'reset)) e))
  (define new-opts (or (for/last ([e (in-list effs)] #:when (and (eq? (car e) 'opts) (cadr e))) (cadr e))
                       (and reset (caddr reset))
                       (pg-opts v)))
  (define snaps0 (if kept-out? (hasheqv) (pg-snaps v)))
  (define moved (and (not reset) (null? effs) (not kept-out?)
                     (not (eqv? node (history-node (transaction-start tr))))
                     (hash-ref (pg-snaps v) node #f)))
  (define-values (units deco)
    (cond
      [reset
       (define units (units->set (cadr reset)))
       (values units (derive-all t units new-opts))]
      [moved (values moved (derive-all t moved new-opts))]
      [(for/or ([e (in-list effs)]) (eq? (car e) 'restyle))
       (values (pg-units v) (derive-all t (pg-units v) new-opts))]
      [(and (changes-empty? c) (null? effs)) (values (pg-units v) (pg-deco v))]
      [(not (equal? new-opts (pg-opts v)))
       (define units (for/fold ([u (if (changes-empty? c) (pg-units v) (decoration-set-map (pg-units v) c))])
                               ([e (in-list effs)] #:when (eq? (car e) 'add))
                       (add-units u (cadr e))))
       (values units (derive-all t units new-opts))]
      [else
       (define units (for/fold ([u (if (changes-empty? c) (pg-units v) (decoration-set-map (pg-units v) c))])
                               ([e (in-list effs)] #:when (eq? (car e) 'add))
                       (add-units u (cadr e))))
       ;; the lines touched: those of the edits and of the units added, each with the line after it
       (define spans
         (append (if (changes-empty? c) '() (for/list ([x (in-list (touched-lines c t))]) (cons (car x) (cdr x))))
                 (for*/list ([e (in-list effs)] #:when (eq? (car e) 'add) [u (in-list (cadr e))]) (cons (car u) (cadr u)))))
       (define n (text-line-count t))
       (define ranges                    ; line ranges (l0 . l1), merged
         (let loop ([rs (sort (for/list ([x (in-list spans)])
                                (cons (line-of t (car x)) (min n (add1 (line-of t (cdr x))))))
                              < #:key car)]
                    [acc '()])
           (cond [(null? rs) (reverse acc)]
                 [(and (pair? acc) (<= (car (car rs)) (add1 (cdar acc))))
                  (loop (cdr rs) (cons (cons (caar acc) (max (cdar acc) (cdr (car rs)))) (cdr acc)))]
                 [else (loop (cdr rs) (cons (car rs) acc))])))
       (define mapped (if (changes-empty? c) (pg-deco v) (decoration-set-map (pg-deco v) c)))
       (define bounds (for/list ([r (in-list ranges)])
                        (cons (text-line->offset t (car r)) (text-line-end t (cdr r)))))
       (define (in-bounds? d) (for/or ([b (in-list bounds)]) (and (<= (car b) (decoration-from d)) (<= (decoration-from d) (cdr b)))))
       (define found (append* (for/list ([r (in-list ranges)]) (derive-lines t units new-opts (car r) (cdr r)))))
       (define had (for*/list ([b (in-list bounds)]
                               [d (in-list (decorations-in mapped (car b) (add1 (cdr b))))]
                               #:when (in-bounds? d))
                     d))
       (values units
               (if (equal? (sort found decoration<?) (sort (remove-duplicates had) decoration<?))
                   mapped
                   (for/fold ([s (decoration-set-filter mapped (lambda (d) (not (in-bounds? d))))]) ([d (in-list found)])
                     (decoration-set-add s d))))]))
  (define gen (if (or reset moved (for/or ([e (in-list effs)]) (eq? (car e) 'add))) (add1 (pg-gen v)) (pg-gen v)))
  (pg units deco (if node (hash-set snaps0 node units) snaps0) new-opts gen))

;; Units added: any unit already starting where one is added goes first (a key-value region opened).
(define (add-units set us)
  (define starts (for/hasheqv ([u (in-list us)]) (values (car u) #t)))
  (define kept (if (for/or ([u (in-list us)]) (pair? (decorations-in set (car u) (cadr u))))
                   (decoration-set-filter set (lambda (d) (not (hash-ref starts (decoration-from d) #f))))
                   set))
  (for/fold ([s kept]) ([u (in-list us)]) (decoration-set-add s (decoration-mark (car u) (cadr u) (caddr u)))))

(define docling-page-field
  (state-field 'docling-page
               #:init (lambda (s) (pg (decoration-set) (decoration-set)
                                      (let ([n (history-node s)]) (if n (hasheqv n (decoration-set)) (hasheqv)))
                                      default-opts 0))
               #:update update))

(define (page-of s) (with-handlers ([exn:fail? (lambda (e) #f)]) (state-field-ref s docling-page-field)))
(define (state-has-page? s) (and (page-of s) #t))
(define (state-page-units s) (let ([p (page-of s)]) (if p (pg-units p) (decoration-set))))
(define (state-page-opts s) (let ([p (page-of s)]) (if p (pg-opts p) default-opts)))
(define (state-units-gen s) (let ([p (page-of s)]) (and p (pg-gen p))))
;; Every unit as (list from to unit), in text order.
(define (state-units-list s)
  (for/list ([d (in-list (sort (decoration-set->list (state-page-units s)) < #:key decoration-from))])
    (list (decoration-from d) (decoration-to d) (decoration-spec d))))

;; ---- the guard ----------------------------------------------------------------------------------------

;; Called with the state the edit was for and the head's position when an edit tries to delete a
;; paragraph's head (Backspace at its start): the Language joins the paragraph to the one before instead
;; (docling-view.rkt's merge), after this transaction is refused, on the tab whose page that state is.
(define head-delete-handler void)
(define (set-docling-head-delete-handler! f) (set! head-delete-handler f))

(define (edit-allowed? s tr)
  (define t (editor-state-text s))
  (define units (state-page-units s))
  (for/and ([r (in-list (changes-replacements (transaction-changes tr)))])
    (define from (car r)) (define to (cadr r)) (define str (caddr r))
    (define l (line-of t from))
    (define ls (text-line->offset t l))
    (define le (text-line-end t l))
    (define head (head-at units ls le))
    (define ok?
      (and head (eq? (hd-kind (dl-head-info head)) 'text)
           (> from ls) (<= to le)
           (not (regexp-match? #rx"[\n\r ]" str))
           (for/and ([d (in-list (decorations-in units from (max to (add1 from))))]
                     #:when (and (< (decoration-from d) to) (> (decoration-to d) from)))
             (dl-break? (decoration-spec d)))))
    (when (and (not ok?) head (= from ls) (= to (add1 ls)) (string=? str "") (> l 1))
      (head-delete-handler s ls))
    ok?))

(define guard
  (transaction-filter
   'docling-guard
   (lambda (s tr)
     (cond
       [(not (state-has-page? s)) tr]
       [(not (transaction-doc-changed? tr)) (caret-after-heads s tr)]
       [(for/or ([e (in-list (transaction-effects tr))]) (effect-of? e page-effect)) (caret-after-heads s tr)]
       [(memq (transaction-annotation tr user-event-annotation #f) '(undo redo)) (caret-after-heads s tr)]
       [(edit-allowed? s tr) (caret-after-heads s tr)]
       [(spaced s tr) => (lambda (tr2) (caret-after-heads s tr2))]
       [(insert-only s tr) => (lambda (tr2) (caret-after-heads s tr2))]
       [else #f]))))

;; The annotations of tr, for a transaction that stands in for it.
(define (annotations-of tr)
  (for*/list ([a (in-list (list user-event-annotation add-to-history-annotation time-annotation))]
              [v (in-value (transaction-annotation tr a 'none))]
              #:unless (eq? v 'none))
    (cons a v)))

;; Typing over a selection the guard will not delete (it crosses a join, a head, a table): the typed
;; text goes in at the selection's start and the selection's text stays, as on text%, where the delete
;; was refused and the insert landed. Only one replacement that inserts something; #f when that insert
;; is refused too.
(define (insert-only s tr)
  (define rs (changes-replacements (transaction-changes tr)))
  (and (= 1 (length rs))
       (let* ([r (car rs)] [from (car r)] [str (regexp-replace* #rx"[\n\r\u2028]" (caddr r) " ")])
         (and (< from (cadr r)) (positive? (string-length str))
              (let ([tr2 (make-transaction s #:changes (list (list from from str))
                                           #:selection (selection-cursor (+ from (string-length str)))
                                           #:effects (transaction-effects tr)
                                           #:annotations (annotations-of tr))])
                (and (edit-allowed? s tr2) tr2))))))

;; A line break that gets in other than by Enter (an extension's insert, a script) becomes a space, so
;; no paragraph is left without its head: tr with each line-break character a space (the same length,
;; so the selection stands), when that edit is allowed; else #f.
(define (spaced s tr)
  (define rs (changes-replacements (transaction-changes tr)))
  (and (for/or ([r (in-list rs)]) (regexp-match? #rx"[\n\r\u2028]" (caddr r)))
       (let ([tr2 (make-transaction
                   s #:changes (for/list ([r (in-list rs)])
                                 (list (car r) (cadr r) (regexp-replace* #rx"[\n\r\u2028]" (caddr r) " ")))
                   #:selection (transaction-selection tr)
                   #:effects (transaction-effects tr)
                   #:annotations (annotations-of tr))])
         (and (edit-allowed? s tr2) tr2))))

;; The caret never rests before a head (a line's first character, U+FFFC): there it goes after the head,
;; or, moving left from just after it, to the end of the line above. A selection's ends likewise.
(define (caret-after-heads s tr)
  (define sel (transaction-selection tr))
  (cond
    [(not sel) tr]
    [else
     (define t (changes-apply (transaction-changes tr) (editor-state-text s)))
     (define len (text-length t))
     (define (before-head? p)
       (and (< p len) (string=? (text-ref-string t p (add1 p)) (string head-char))
            (= p (text-line->offset t (text-offset->line t p)))))
     (define old (sel-range-head (selection-main (editor-state-selection s))))
     (define (fix p) (cond [(not (before-head? p)) p]
                           [(and (= old (add1 p)) (> p 0) (not (transaction-doc-changed? tr))) (sub1 p)]
                           [else (add1 p)]))
     (define rs (for/list ([r (in-list (selection-ranges sel))])
                  (define a (sel-range-anchor r)) (define h (sel-range-head r))
                  (if (= a h) (let ([p (fix h)]) (sel-range p p)) (sel-range (if (before-head? a) (add1 a) a) (fix h)))))
     (if (equal? rs (selection-ranges sel))
         tr
         (transaction-with-selection tr (make-selection rs (selection-main-index sel))))]))

;; ---- registration -------------------------------------------------------------------------------------

;; touched-lines as line-decorations.rkt has it (required here would pull its style-source registration)
(define (touched-lines c t)
  (define len (text-length t))
  (for/list ([r (in-list (changes-replacements c))])
    (define from (changes-map-pos c (car r) #:side 'before))
    (define to (min len (+ from (string-length (caddr r)))))
    (cons (min from len) to)))

;; Its decorations change only on the lines it derived again (and everywhere after a reset or a history
;; move, when its set is new): the view's text-style runs are swept where it says.
(register-style-source! 'docling-page
                        (lambda (old new tr)
                          (define c (transaction-changes tr))
                          (cond
                            [(or (for/or ([e (in-list (transaction-effects tr))]) (effect-of? e page-effect)) (memq (transaction-annotation tr user-event-annotation #f) '(undo redo))) 'all]
                            [(changes-empty? c) '()]
                            [else
                             (define t (editor-state-text new))
                             (for/list ([x (in-list (touched-lines c t))])
                               (define l0 (line-of t (car x)))
                               (define l1 (min (text-line-count t) (add1 (line-of t (cdr x)))))
                               (cons (text-line->offset t l0) (text-line-end t l1)))])))

(register-engine-extension! 'docling 'docling-page
                            (list docling-page-field
                                  (decoration-provider 'docling-page (lambda (s) (let ([p (page-of s)]) (if p (pg-deco p) (decoration-set)))))
                                  guard)
                            #:priority 300)
