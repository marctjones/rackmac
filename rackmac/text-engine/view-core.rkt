#lang racket/base
;; The new engine's view, without a window system (view.rkt puts it on a racket/gui canvas; the app on
;; Rally puts it in a Rally element). text-view-mixin adds it to a host class that has refresh,
;; get-client-size, is-shown? and focus, and calls on-char, on-event and on-focus with racket/gui-style
;; key and mouse events; the host draws it with paint-on! and may override the host hooks below.
;;
;; The view (docs/TEXT-ENGINE-DESIGN.md §5, §6, §8 Phase 3): one canvas% that draws a
;; rackmac-text editor-state through the drawing layer (rackmac/ui/gfx.rkt), plain text, wrapped at
;; the prose measure, at the view's width, or not at all (then scrolled sideways to follow the
;; caret), with folds the caret steps over; and a shared document several views show at once, each
;; with its own scroll position, so editing in one is followed by the others.
;;
;; Promoted from the Phase 2 spike (tools/text-view-spike/, which now re-exports this module) and
;; given the editing it lacked: selecting with the mouse and with Shift, by word and by line,
;; the clipboard, Undo and Redo through rackmac-text's history (typing within 500 ms joins one
;; step), a sideways scroll when unwrapped, and `appearance-changed!` for a light or dark change.
;; Not here: input-method composition shown inline (criterion 3 of §6), several selections.
;;
;; Marks: every provider's `mark` decorations are drawn, each by its spec (mark-style.rkt): a registered
;; mark kind's name (drawn in its style; the mark the selection is exactly on, of a kind that says so, as the
;; current one: a stronger wash and an outline), or a mark-style an extension makes (a background wash, a
;; straight or wavy underline, each a ui/tokens.rkt role). Washes go under the text, underlines over it.
;;
;; A right-click (or a Control-click) selects the word under the pointer unless it lands in the
;; selection, then calls the handler given to `set-view-context-handler!` (by ui/context-menu.rkt,
;; which builds the app's context menu), so the view itself never names a command.
;;
;; Phase 4, F0 (TEXT-ENGINE-DESIGN §8): a view made with `decorated? #t` (Markdown in the engine,
;; behind Settings > Experimental) also draws every provider's `replace` decorations by their kind
;; (view-kinds.rkt: a fold's chip, a checkbox with a click), widgets as blocks below their row (an
;; image preview), and `mark` decorations whose spec is a text-style as the text's own font, so rows
;; of several sizes share a page and each row has its own height. A view without it (plain text)
;; lays out and draws as before. Any view keeps the selection out of replaced ranges: the caret is
;; before or after one, never inside (doc-dispatch!).
;;
;; Keys: the view takes the keys that move and edit (letters, Return, Backspace and Delete, the
;; arrows with Shift, Option and Command, Home, End, Page Up and Down). Any other key with Command,
;; Control or Option goes to `on-key`, which the app uses to run its commands (Save, Undo, Copy),
;; so the view never names a command.
(require racket/class racket/draw racket/list racket/file racket/string
         "layout.rkt" "mark-style.rkt" "view-kinds.rkt" "../../rally/gfx.rkt" "../ui/tokens.rkt"
         (only-in "../host.rkt" call-soon call-after clipboard-text set-clipboard-text!)
         "caret-stops.rkt"
         (only-in "edit-planners.rkt" plan-edit kind-copy-filter kind-paste-filter kind-copied!)
         (only-in "state-kind.rkt" state-kind)
         (only-in "live-docs.rkt" register-live-doc!)
         (only-in "../ui/layout.rkt" centered-inset prose-measure editor-inset-x)
         (only-in "../owner.rkt" register-undo!)
         "../text-lib.rkt")
(provide (struct-out shared-doc) make-shared-doc doc-dispatch! doc-watch! doc-unwatch!
         open-state string->state
         text-view-mixin text-view-class set-text-view-class! default-text-view-class! view-font view-context-handler set-view-context-handler!
         paint-state-pages!   ; Print and Export as PDF (G1)
         ;; F0b, for F3's links and checkboxes; several, each undone with its extension (#571, REGIONS)
         add-view-command-click-handler! remove-view-command-click-handler!
         add-view-hover-handler! remove-view-hover-handler!
         view-clipboard-writer view-clipboard-reader view-clipboard-owner word-boundary
         prose-line-spacing code-line-spacing)

;; ---- the view class the host installs ----------------------------------------------------------
;; The class a document makes its views with (document.rkt's make-view): text-view-mixin over the
;; host's surface. view.rkt installs its racket/gui canvas view; the app on Rally installs its own.
(define the-view-class #f)
(define (text-view-class)
  (or the-view-class
      (raise-arguments-error 'text-view-class "no host has installed a text view class"
                             "expected" "view.rkt (racket/gui) or the Rally view to be loaded")))
(define (set-text-view-class! c) (set! the-view-class c))
;; Installs c unless a host already chose: view.rkt's canvas view is the default, and loading it
;; (through an extension that still reaches racket/gui) must not replace the Rally view.
(define (default-text-view-class! c) (unless the-view-class (set! the-view-class c)))

;; ---- the shared document ----------------------------------------------------------------------

;; state: the editor-state now. views: the views showing it. watchers: procedures called with
;; (old new transaction) after each change, after the views (the app's document listens here).
;; guard: (transaction -> boolean): whether a transaction that changes the text may apply (a
;; read-only document says no); a transaction that only moves the selection always applies.
(struct shared-doc ([state #:mutable] [views #:mutable] [watchers #:mutable] [guard #:mutable]))
(define (make-shared-doc state #:guard [guard (lambda (tr) #t)])
  (define d (shared-doc state '() '() guard))
  ;; reachable by what a change outside any one document reaches (live-docs.rkt)
  (register-live-doc! d (lambda () (shared-doc-state d)) (lambda (tr) (doc-dispatch! d tr)))
  d)

(define (doc-watch! d proc) (set-shared-doc-watchers! d (append (shared-doc-watchers d) (list proc))))
(define (doc-unwatch! d proc) (set-shared-doc-watchers! d (remq proc (shared-doc-watchers d))))

;; Applies tr (the guard, the state's filters, then the state, then its listeners) and tells every
;; view, then every watcher. The new state, or #f when refused. They are told the transaction the
;; filters let through, which one may have rewritten (Docling's page guard turns a line break into
;; a space; an extension's filter may change an edit: #558), so what maps positions through it
;; (markers, comment anchors) maps them through the edit that was made. A selection that would end
;; inside a replaced range is moved to its edge first (outside-replaces), in a second,
;; selection-only transaction applied before anyone is told: the views and watchers see one change,
;; old to new.
(define (doc-dispatch! d tr)
  (define old (shared-doc-state d))
  (define-values (n tr*)
    (if (or (not (transaction-doc-changed? tr)) ((shared-doc-guard d) tr))
        (state-dispatch/filtered old tr)
        (values #f #f)))
  (define new
    (let* ([sel (and n (outside-replaces old n))]
           [n1 (if sel (state-dispatch n (make-transaction n #:selection sel)) n)]
           [sel2 (and n1 (outside-hidden n1 (transaction-doc-changed? tr)))])
      (if sel2 (state-dispatch n1 (make-transaction n1 #:selection sel2)) n1)))
  (when new
    (set-shared-doc-state! d new)
    (for ([v (in-list (shared-doc-views d))]) (send v doc-changed! old new tr*))
    (for ([w (in-list (shared-doc-watchers d))]) (w old new tr*)))
  new)

;; The selection of s with each end that lies strictly inside hidden characters (Markdown's hidden
;; markup, caret-stops.rkt) moved to its stop, or #f when neither does.
(define (outside-hidden s edited?)
  (define m (selection-main (editor-state-selection s)))
  (define a (sel-range-anchor m)) (define h (sel-range-head m))
  (define caret? (= a h))
  (define a* (caret-inside-stop s a #:edited? edited? #:caret? caret?))
  (define h* (if caret? a* (caret-inside-stop s h #:edited? edited? #:caret? caret?)))
  (and (or a* h*) (selection-single (or a* a) (or h* h))))

;; The selection of new moved out of any replaced range it ends inside, or #f when it ends in none.
;; Each end goes to the edge it was moving toward: a caret moving right (from old's caret) to the
;; range's end, moving left to its start; a range's head outward from its anchor, its anchor
;; outward from its head, so a selection that reaches into a replaced range takes all of it.
(define (outside-replaces old new)
  (define m (selection-main (editor-state-selection new)))
  (define a (sel-range-anchor m)) (define h (sel-range-head m))
  (define (inside p)
    (for/first ([dd (in-list (state-decorations-in new p p))]
                #:when (and (eq? (decoration-kind dd) 'replace) (< (decoration-from dd) p (decoration-to dd))))
      dd))
  (define (out p toward-end?)
    (let loop ([p p] [n 0])
      (define r (and (< n 8) (inside p)))
      (if r (loop (if toward-end? (decoration-to r) (decoration-from r)) (add1 n)) p)))
  (cond
    [(not (or (inside a) (inside h))) #f]
    [(= a h)
     (define c0 (sel-range-head (selection-main (editor-state-selection old))))
     (selection-cursor (out h (>= h c0)))]
    [else (selection-single (out a (< h a)) (out h (> h a)))]))

;; A state for a file's bytes (invalid UTF-8 replaced), or for a string, with undo and folds (the
;; view needs the fold field).
(define (open-state path)
  (make-editor-state (bytes->text (file->bytes path)) #:extensions (list (history-extension) fold-extension)))
(define (string->state str)
  (make-editor-state str #:extensions (list (history-extension) fold-extension)))

;; What a right-click on a view does after it has placed the selection: (view x y) -> any, or #f
;; for nothing. ui/context-menu.rkt sets it to pop up the app's context menu for the view's tab.
;; A plain variable, not a parameter: it is set once, at load, for every thread.
(define context-handler #f)
(define (view-context-handler) context-handler)
(define (set-view-context-handler! f) (set! context-handler f))
;; What a Command-click does in a decorated view (F3's links: md-engine-inline.rkt adds one): (view
;; pos) -> boolean, #t when it took the click (the caret then stays). Several may be added (#571): a
;; Command-click asks the actions of the ranges under it first (an extension's decoration style,
;; rackmac/api: `region-actions` below), innermost first, then these in the order they were added,
;; until one takes the click; when none does, the click places the caret as any click does.
;; Each add records an owner.rkt undo, so a handler goes with the extension that added it.
(define command-click-handlers '())
;; F0b: what the pointer is over in a decorated view (F3: a link's target in the status line, a
;; pointing hand over a link while Command is held, an arrow over a checkbox): (view pos mods) ->
;; a cursor, 'hand, 'arrow or 'ibeam, or #f for the I-beam. pos is the position under the pointer,
;; or #f when it left the view; mods, the modifier keys held, a list of 'command 'control 'shift
;; 'option. Called on mouse motion (not while dragging a selection), when the pointer leaves, and
;; when a modifier key is pressed or released with the pointer still. Every handler is called (each
;; may act: F2's fold triangle, F3's status line), the ranges' own hover actions first, then these
;; in the order added; the first cursor that is not #f wins (#571).
(define hover-handlers '())
(define-syntax-rule (define-handler-list add! remove! var kind)
  (begin
    (define (add! f)
      (set! var (append var (list f)))
      (register-undo! kind (lambda () (remove! f))))
    (define (remove! f) (set! var (remq f var)) (void))))
(define-handler-list add-view-command-click-handler! remove-view-command-click-handler! command-click-handlers 'view-command-click)
(define-handler-list add-view-hover-handler! remove-view-hover-handler! hover-handlers 'view-hover)
;; Calls a handler; one that raises is logged and counts as declining, so the others still run.
(define (call-handler who f . args)
  (with-handlers ([exn:fail? (lambda (e) (log-error "rackmac view: a ~a handler failed: ~a" who (exn-message e)) #f)])
    (apply f args)))

;; The actions under `key` ('click, 'command-click, 'hover) of the extension decorations holding pos
;; in state s, innermost (shortest) range first. A range holds pos when from <= pos <= to, both ends
;; counted, as for a region's keys (docs/REGION-KEYMAP-DESIGN.md §3). An action is the procedure
;; buffer-api.rkt put in the decoration's style (a mark's spec): (view pos) or (view pos mods).
(define (region-actions s pos key)
  (define ds
    (for/list ([d (in-list (state-decorations-in s (max 0 (sub1 pos)) (add1 pos)))]
               #:when (and (eq? (decoration-kind d) 'mark)
                           (<= (decoration-from d) pos (decoration-to d))
                           (let ([sp (decoration-spec d)]) (and (hash? sp) (hash-ref sp key #f) #t))))
      d))
  (for/list ([d (in-list (sort ds < #:key (lambda (d) (- (decoration-to d) (decoration-from d)))))])
    (hash-ref (decoration-spec d) key)))
;; The modifier keys an event (mouse or key) holds, as the hover handler gets them.
(define (event-mods e)
  (append (if (send e get-meta-down) '(command) '()) (if (send e get-control-down) '(control) '())
          (if (send e get-shift-down) '(shift) '()) (if (send e get-alt-down) '(option) '())))
;; Command-click: Command on the Mac, Ctrl elsewhere (md-links' Ctrl+click off the Mac).
(define (command-down? e)
  (if (eq? (system-type) 'macosx) (send e get-meta-down) (send e get-control-down)))
(define (context-click-event? e)
  (or (send e button-down? 'right)
      (and (eq? (system-type 'os) 'macosx) (send e button-down? 'left) (send e get-control-down))))

;; Editing where what shows is not the text (Markdown's Formatted view hides markup), and Copy and Paste there:
;; the planners and clipboard filters registered for the document's kind (edit-planners.rkt), read from its state
;; (state-kind.rkt).

;; The clipboard, as parameters so tests never touch the system's, over the host's plain-text
;; clipboard (Rally's host/window.rkt). view-clipboard-owner tells whether the clipboard still holds
;; the writer's last string: the same value while it does, #f once anything else is there.
;; Another copy of the very same string reads as still the writer's (rally#43 gives the host's
;; change count, which tells them apart).
(define last-written #f)   ; (box string): the writer's last string, a fresh box per write
(define view-clipboard-writer
  (make-parameter (lambda (s time)
                    (set-clipboard-text! s)
                    (set! last-written (box s)))))
(define view-clipboard-reader
  (make-parameter (lambda () (or (clipboard-text) ""))))
;; What identifies the clipboard's contents now: the same value while they are the writer's last
;; string, another once anything else has been copied. #f when the writer's string is gone;
;; 'untracked before the default writer has written (a test's writer: the string alone decides).
(define view-clipboard-owner
  (make-parameter (lambda ()
                    (cond [(not last-written) 'untracked]
                          [(equal? (clipboard-text) (unbox last-written)) last-written]
                          [else #f]))))

;; ---- words ------------------------------------------------------------------------------------

(define (word-char? c) (or (char-alphabetic? c) (char-numeric? c) (char=? c #\_) (char=? c #\')))

;; From pos, the next word boundary toward dir (+1 or -1): past any spaces and punctuation, then
;; to the end (or start) of the word, as Option-arrow moves on a Mac.
(define (word-boundary t pos dir)
  (define len (text-length t))
  (define (ch p) (text-char-ref t p))
  (cond
    [(> dir 0)
     (let* ([p (let skip ([p pos]) (if (and (< p len) (not (word-char? (ch p)))) (skip (add1 p)) p))])
       (let word ([p p]) (if (and (< p len) (word-char? (ch p))) (word (add1 p)) p)))]
    [else
     (let* ([p (let skip ([p pos]) (if (and (> p 0) (not (word-char? (ch (sub1 p))))) (skip (sub1 p)) p))])
       (let word ([p p]) (if (and (> p 0) (word-char? (ch (sub1 p)))) (word (sub1 p)) p)))]))

;; As word-boundary, over what shows: hidden markup (a link's `](url)`, a bold word's `**`) is passed
;; over as if it were not there, so Option-Delete deletes the next word that shows, never markup alone.
(define (visible-word-boundary s pos dir)
  (define t (editor-state-text s))
  (define len (text-length t))
  (define (ch p) (text-char-ref t p))
  (cond
    [(> dir 0)
     (let* ([p (let skip ([p pos]) (if (and (< p len) (or (hidden-at s p) (not (word-char? (ch p))))) (skip (add1 p)) p))])
       (let word ([p p] [end p])
         (cond [(>= p len) end]
               [(hidden-at s p) (word (add1 p) end)]
               [(word-char? (ch p)) (word (add1 p) (add1 p))]
               [else end])))]
    [else
     (let* ([p (let skip ([p pos]) (if (and (> p 0) (or (hidden-at s (sub1 p)) (not (word-char? (ch (sub1 p)))))) (skip (sub1 p)) p))])
       (let word ([p p] [start p])
         (cond [(<= p 0) start]
               [(hidden-at s (sub1 p)) (word (sub1 p) start)]
               [(word-char? (ch (sub1 p))) (word (sub1 p) (sub1 p))]
               [else start])))]))

;; The word around pos, for a double click: (values from to); a run of non-word characters when
;; pos is not in a word.
(define (word-around t pos)
  (define len (text-length t))
  (define (ch p) (text-char-ref t p))
  (cond
    [(zero? len) (values 0 0)]
    [else
     (define p (min pos (sub1 len)))
     (define kind (word-char? (ch p)))
     (define (same? q) (eq? (and (word-char? (ch q)) #t) (and kind #t)))
     (define from (let back ([q p]) (if (and (> q 0) (same? (sub1 q)) (not (char=? (ch (sub1 q)) #\newline))) (back (sub1 q)) q)))
     (define to (let fwd ([q p]) (if (and (< q len) (same? q) (not (char=? (ch q) #\newline))) (fwd (add1 q)) q)))
     (values from (max to (min len (add1 p))))]))

;; ---- click results (F0b) -----------------------------------------------------------------------

;; What a replace kind's or a gutter kind's click returned (view-kinds.rkt), made on state s, as a
;; transaction, or #f when it took no click. m: the main selection range, mapped through the edits.
(define (click-result->transaction s result m)
  (cond
    [(transaction? result) result]
    [(pair? result)
     (define edits (filter (lambda (x) (and (list? x) (= (length x) 3) (exact-integer? (car x)))) result))
     (define effs (filter effect? result))
     (cond
       [(pair? edits)
        (define cs (changes (editor-state-length s) edits))
        (make-transaction s #:changes cs #:effects effs
                          #:selection (selection-single (changes-map-pos cs (sel-range-anchor m))
                                                        (changes-map-pos cs (sel-range-head m)))
                          #:annotations (list (cons user-event-annotation 'toggle)
                                              (cons time-annotation (current-inexact-milliseconds))))]
       [(pair? effs) (make-transaction s #:effects effs)]
       [else #f])]
    [else #f]))

;; ---- painting a row (the view, and print: paint-state-pages!) ---------------------------------

;; A row as drawn: (cons x string) for text in the view's font and ink, (list 'fold x w) for a
;; replaced range with no kind of its own (a fold's placeholder); in a decorated view also
;; (vector 'text x string font color dy) for styled text (dy: from the row's top), (vector 'replace
;; x w spec) for a replaced range drawn by its kind, (vector 'widget y w h spec) for a widget,
;; y from the row's top.
(define (layout-row-parts L r font [gutter-w 0])
  (define plain-dy (lay-text-dy L))
  (append
   (painted-parts L r font)
   (margin-parts L r font gutter-w)
   (for*/list ([sg (in-list (row-segs r))]
               [p (in-list (cond
                             [(eq? (seg-kind sg) 'hidden) '()]      ; hidden markup: not drawn
                             [(eq? (seg-kind sg) 'fold)
                              (define sp (seg-font sg))
                              (if (and sp (replace-kind-of sp))
                                  (list (vector 'replace (seg-x sg) (seg-w sg) sp))
                                  (list (list 'fold (seg-x sg) (seg-w sg)
                                              (if (= (row-base r) (lay-base L)) plain-dy (- (row-base r) (- (lay-base L) plain-dy))))))]
                             [(and (eq? (seg-font sg) font) (not (seg-color sg)) (= (row-base r) (lay-base L)))
                              (row-text-pieces L sg)]
                             [else
                              (define dy (- (row-base r) (seg-ascent L sg)))
                              (for/list ([pc (in-list (row-text-pieces L sg))])
                                (vector 'text (car pc) (cdr pc) (seg-font sg) (seg-color sg) dy))]))])
     p)
   (let loop ([ws (row-widgets r)] [y (+ (row-text-h r) widget-gap)] [acc '()])
     (if (null? ws)
         (reverse acc)
         (let ([w (car ws)])
           (loop (cdr ws) (+ y (vector-ref w 2) widget-gap)
                 (cons (vector 'widget y (vector-ref w 1) (vector-ref w 2) (vector-ref w 0)) acc)))))))
;; What a line-layout/painted draws on a row of its line (view-kinds.rkt): (vector 'band x w color)
;; under the text (drawn first: under-part?), (vector 'vrule x) for each rule, (vector 'hrule x w),
;; and on the line's first row (vector 'text x marker font 'text dy) for its marker.
(define (painted-parts L r font)
  (define-values (ll ls) (line-layout-at L (row-start r)))
  (cond
    [(not (line-layout/painted? ll)) '()]
    [else
     (define x (row-indent L ll ls ls))
     (define right (max (+ x 40) (or (lay-wrap L) (+ x 600))))
     (append
      (let ([b (line-layout/painted-band ll)]) (if b (list (vector 'band x (- right x) b)) '()))
      (for/list ([rx (in-list (line-layout/painted-rules ll))]) (vector 'vrule rx))
      (if (line-layout/painted-hr? ll) (list (vector 'hrule x (- right x))) '())
      (let ([m (line-layout/painted-marker ll)])
        (if (and m (= (row-start r) ls))
            (let* ([mw (text-width (measure-gfx) m font)]
                   [dy (- (row-base r) (vector-ref (lay-font-metrics L font) 2))])
              (list (vector 'text (- x mw marker-gap) m font 'text-2 dy)))
            '())))]))
(define marker-gap 6)
(define (under-part? p) (and (vector? p) (eq? (vector-ref p 0) 'band)))

;; F0b: what a row's line decorations draw in the left margin (x < 0, from the text's left edge):
;; (vector 'gutter x w spec) for each gutter kind's spec, in the gutter column just left of the text,
;; and (vector 'label x string font color dy) for its line-styles' labels, joined, right-aligned left
;; of the gutter, on the row's baseline. Nothing on a row with no line decorations.
(define (margin-parts L r font gutter-w)
  (define specs (row-lines r))
  (cond
    [(null? specs) '()]
    [else
     (define gx (- (+ gutter-w margin-gap)))
     (define gutters (for/list ([sp (in-list specs)] #:when (gutter-kind-of sp)) (vector 'gutter gx gutter-w sp)))
     (define styles (for/list ([sp (in-list specs)] #:when (and (line-style? sp) (line-style-label sp))) sp))
     (cond
       [(null? styles) gutters]
       [else
        (define lf (label-font font))
        (define str (string-join (map line-style-label styles) " · "))
        (define lw (label-width str lf))
        (define color (or (for/or ([sp (in-list styles)]) (line-style-label-color sp)) 'text-2))
        (define right (if (> gutter-w 0) (- gx margin-gap) (- margin-gap)))
        (define dy (- (row-base r) (vector-ref (lay-font-metrics L lf) 2)))
        (cons (vector 'label (- right lw) str lf color dy) gutters)])]))

(define (kind-ctx resource-dir font ink quiet) (hasheq 'resource-dir resource-dir 'font font 'ink ink 'quiet quiet))
;; Draws a row's parts (layout-row-parts) with its left edge at x and its top at y; lh: its text
;; band's height; dy: where text in the lay's font sits from the row's top (lay-text-dy).
(define (paint-row-parts! g parts x y lh ink quiet dy font resource-dir)
  (for ([p (in-list parts)])
    (cond
      [(vector? p)
       (case (vector-ref p 0)
         [(text) (draw-text! g (vector-ref p 2) (+ x (vector-ref p 1)) (+ y (vector-ref p 5)) (vector-ref p 3)
                             (let ([c (vector-ref p 4)]) (if c (token c) ink)))]
         [(replace)
          (define sp (vector-ref p 3))
          ((replace-kind-draw (replace-kind-of sp)) g sp (+ x (vector-ref p 1)) y (vector-ref p 2) lh (kind-ctx resource-dir font ink quiet))]
         [(gutter)
          (define sp (vector-ref p 3))
          ((gutter-kind-draw (gutter-kind-of sp)) g sp (+ x (vector-ref p 1)) y (vector-ref p 2) lh (kind-ctx resource-dir font ink quiet))]
         [(label)
          (draw-text! g (vector-ref p 2) (+ x (vector-ref p 1)) (+ y (vector-ref p 5)) (vector-ref p 3) (token (vector-ref p 4)))]
         [(band) (fill-rect! g (token (vector-ref p 3)) (+ x (vector-ref p 1)) y (vector-ref p 2) lh)]
         [(vrule) (fill-rect! g (token 'stroke) (+ x (vector-ref p 1)) y 2 lh)]
         [(hrule) (fill-rect! g (token 'stroke) (+ x (vector-ref p 1)) (+ y (quotient lh 2)) (vector-ref p 2) 1)]
         [(widget)
          (define sp (vector-ref p 4))
          (define k (widget-kind-of sp))
          (when k ((widget-kind-draw k) g sp x (+ y (vector-ref p 1)) (vector-ref p 2) (vector-ref p 3) (kind-ctx resource-dir font ink quiet)))])]
      [(string? (cdr p)) (draw-text! g (cdr p) (+ x (car p)) (+ y dy) font ink)]
      [else
       (define px (cadr p)) (define pw (caddr p))
       (gfx-set-smoothing! g 'smoothed)
       (stroke-rounded-rect! g (token 'stroke) 1 (+ x px 1.5) (+ y 2.5) (- pw 3) (- lh 5) 3)
       (gfx-set-smoothing! g 'aligned)
       (draw-text! g " … " (+ x px) (+ y (cadddr p)) font quiet)])))

;; Paints state s on dc a page at a time, for Print and Export as PDF (G1): its rows wrapped at the
;; page's width less two margins, in font, as a view of the same kind draws them (decorated?: the
;; replace kinds, widgets and text styles; resource-dir: as the view's), in the current appearance's
;; ink on no ground (paper is the ground), with no caret or selection, no marks of a kind that is not
;; printed (Find's matches, misspellings: the screen's, not the document's), and no gutter (a fold's disclosure is a
;; control, not the document). Other marks print (a mark-style's wash, underline or strike: struck
;; text must not print plain), and a line-style's space and its label, the label in the margin.
;; Folded text prints as the view shows it, its chip. A row that does not fit below the last
;; starts a new page; a row taller than a page is put on a page of its own and cut by its edge.
;; Sends dc start-page and end-page for each page (the caller sends start-doc and end-doc), and
;; returns the number of pages: at least 1, an empty page for empty text.
(define (paint-state-pages! s dc #:font font #:width page-w #:height page-h #:margin [m 72]
                            #:decorated? [decorated? #f] #:resource-dir [resource-dir #f])
  (define g (->gfx dc))
  (define t (editor-state-text s))
  (define ww (max 40 (- page-w (* 2 m))))
  (define lines (if decorated? (state-line-decorations s) (vector)))
  (define-values (gutter-w label-w) (line-margins lines font))   ; labels go in the page's left margin
  (define L
    (if decorated?
        (let-values ([(folds specs) (state-replaces s)])
          (make-lay t folds font #:wrap ww #:specs specs #:styles (state-text-styles s) #:widgets (state-widgets s)
                    #:lines lines #:line-layouts (state-line-layout-sets s)
                    #:ctx (hasheq 'resource-dir resource-dir 'font font)))
        (make-lay t (state-folds s) font #:wrap ww)))
  (define ink (token 'text))
  (define quiet (token 'text-2))
  (define bottom (- page-h m))
  (send dc start-page)
  (gfx-set-smoothing! g 'smoothed)
  (let loop ([p 0] [y m] [pages 1])
    (cond
      [(not p) (send dc end-page) pages]
      [else
       (define r (layout-row L p))
       (define new-page? (and (> (+ y (row-h r)) bottom) (> y m)))
       (when new-page?
         (send dc end-page)
         (send dc start-page)
         (gfx-set-smoothing! g 'smoothed))
       (define y* (if new-page? m y))
       (define parts (filter (lambda (p) (not (and (vector? p) (eq? (vector-ref p 0) 'gutter)))) (layout-row-parts L r font 0)))
       (define ty (+ y* (row-above r)))
       (define marks
         (if decorated?
             (mark-spans L r (or (row-next r) (text-length t))
                         (filter (lambda (mk) (printed-mark-spec? (caddr mk))) (visible-marks s L (list r)))
                         0 0)
             '()))
       ;; marks on whole pixels, as the screen draws them; the text smoothed
       (gfx-set-smoothing! g 'aligned)
       (paint-marks! g marks m ty (row-text-h r))
       (gfx-set-smoothing! g 'smoothed)
       (paint-row-parts! g parts m ty (row-text-h r) ink quiet (lay-text-dy L) font resource-dir)
       (gfx-set-smoothing! g 'aligned)
       (paint-underlines! g marks m ty (row-ul L r font) (row-text-h r))
       (gfx-set-smoothing! g 'smoothed)
       (loop (row-next r) (+ y* (row-h r)) (if new-page? (add1 pages) pages))])))

;; ---- marks: what the view and the printed page draw for `mark` decorations -----------------------

;; Where row r's underlines go, from its top: just under the text's bottom, inside the band.
;; A row in the view's font alone keeps the place it had before F0.
(define (row-ul L r font)
  (define m (lay-font-metrics L font))
  (define bottom
    (if (= (row-base r) (lay-base L))
        (+ (lay-text-dy L) (vector-ref m 0))
        (+ (row-base r) (for/fold ([d (vector-ref m 1)]) ([sg (in-list (row-segs r))] #:when (eq? (seg-kind sg) 'text))
                          (max d (vector-ref (lay-font-metrics L (seg-font sg)) 1))))))
  (min (- (row-text-h r) 1) (+ (exact-round* bottom) 1)))

;; From `from` to `to`, the part on row r (which ends at r-end) as (x0 . x1), or #f; past the
;; row's end (its line break) it reaches 6 px further, as a selection does.
(define (span L r r-end from to)
  (and (< from to) (< from r-end) (> to (row-start r))
       (cons (row-x-of L r (max from (row-start r)))
             (if (>= to r-end) (+ (row-x-of L r r-end) 6) (row-x-of L r to)))))
;; Row r's marks, each with its style (mark-style.rkt's spec->mark-style): a mark of a kind drawn as
;; current (current-mark-spec?, Find's matches) is 'match-current when the selection is exactly on it. An underline stops at
;; the row's last character: unlike a wash, it does not reach past a line break.
(define (mark-spans L r r-end marks sf st)
  (for*/list ([m (in-list marks)]
              [style (in-value (let ([s (spec->mark-style (caddr m))])
                                 (if (and (= (car m) sf) (= (cadr m) st) (current-mark-spec? (caddr m))) 'match-current s)))]
              [sp (in-value (if (and (mark-style? style) (not (mark-style-background style)))
                                (span L r r-end (car m) (min (cadr m) (row-text-end r r-end)))
                                (span L r r-end (car m) (cadr m))))]
              #:when sp)
    (list (car sp) (cdr sp) style)))
;; Where row r's text ends: before its line break, when it ends at one.
(define (row-text-end r r-end) (if (and (row-hard? r) (row-next r)) (sub1 r-end) r-end))

;; The `mark` decorations of every provider that meet the rows shown, as (list from to spec).
(define (visible-marks s L rows)
  (cond
    [(null? rows) '()]
    [else
     (define from (row-start (car rows)))
     (define to (or (row-next (last rows)) (text-length (lay-text L))))
     ;; a text-style mark is the text's own font (the layout's), not a wash or an underline
     (for/list ([d (in-list (state-decorations-in s from (max to (add1 from))))]
                #:when (and (eq? (decoration-kind d) 'mark) (not (text-style? (decoration-spec d)))))
       (list (decoration-from d) (decoration-to d) (decoration-spec d)))]))
;; Marks under the text: each a wash in its token's color; the current match a stronger wash and
;; a 2 px outline in `warning` (ochre ink), within its row's band, so it is told by its shape as
;; well as its color (docs/UI-DESIGN.md 1.2), and a row drawn alone draws all of it.
(define (paint-marks! g marks x0 y lh)
  (for ([m (in-list marks)])
    (define x (+ x0 (car m))) (define w (- (cadr m) (car m)))
    (define style (caddr m))
    (when (> w 0)
      (cond [(symbol? style) (fill-rect! g (token style) x y w lh)]
            [(mark-style-background style) (fill-rect! g (token (mark-style-background style)) x y w lh)])
      (when (eq? style 'match-current)
        (define ink (token 'warning))
        ;; the sides just outside the match, so they cut no letter; top and bottom inside the band
        (fill-rect! g ink (- x 2) y (+ w 4) 2)
        (fill-rect! g ink (- x 2) (+ y lh -2) (+ w 4) 2)
        (fill-rect! g ink (- x 2) y 2 lh)
        (fill-rect! g ink (+ x w) y 2 lh)))))

;; Underlines over the text, inside the row's band: just under the text's bottom (through the
;; descenders, as other Mac apps draw a misspelling), a straight line 1 px or a wave 2 px high
;; (troughs on that line, crests 2 px above), in the token's exact color (unsmoothed).
;; 'strike: a straight line through the text's middle (about half its x-height above the baseline).
(define (paint-underlines! g marks x0 y ul th)
  (for ([m (in-list marks)]
        #:when (and (mark-style? (caddr m)) (mark-style-underline (caddr m))))
    (define style (caddr m))
    (define x (+ x0 (car m))) (define x1 (+ x0 (cadr m)))
    (define uy (+ y ul))
    (define color (token (mark-style-underline-color style)))
    (when (> x1 x)
      (case (mark-style-underline style)
        [(straight) (fill-rect! g color x uy (- x1 x) 1)]
        [(strike) (fill-rect! g color x (- uy (exact-round* (* 0.38 th))) (- x1 x) 1)]
        [else
         (gfx-set-smoothing! g 'unsmoothed)
         (for ([xa (in-range x x1 2)] [i (in-naturals)])
           (define xb (min x1 (+ xa 2)))
           (define-values (ya yb) (if (even? i) (values uy (- uy 2)) (values (- uy 2) uy)))
           (stroke-line! g color 1 xa ya xb yb))
         (gfx-set-smoothing! g 'aligned)]))))

;; An input method's composition (ui/input-method.rkt), drawn at the caret x on the row whose text
;; band starts at y: on the ground, so it covers what follows the caret on that row until it is
;; committed (the row is not laid out again for it), underlined, the clause being converted more
;; heavily, with the caret where the input method puts it. Its text, clause start and length: cm.
(define (paint-composition! g cm x y lh ink font dy)
  (define text (vector-ref cm 0))
  (define c0 (min (vector-ref cm 1) (string-length text)))
  (define c1 (min (string-length text) (+ c0 (vector-ref cm 2))))
  (define (x-at i) (+ x (text-width g (substring text 0 i) font)))
  (define tw (- (x-at (string-length text)) x))
  (fill-rect! g (token 'surface) x y (+ tw 2) lh)
  (draw-text! g text x (+ y dy) font ink)
  (define uy (+ y lh -2))
  (fill-rect! g ink x uy tw 1)
  (when (< c0 c1) (fill-rect! g ink (x-at c0) (sub1 uy) (- (x-at c1) (x-at c0)) 2))
  (fill-rect! g ink (x-at c0) y 2 lh))

;; ---- the view ---------------------------------------------------------------------------------

;; What a row in a frame draws: its y, its parts, its selection span (x0 . x1) or #f, its caret's x
;; or #f, and its marks: a (list x0 x1 style) for each `mark` decoration on it, style
;; 'match-current or a mark-style (see mark-spans). Two equal specs draw the same pixels, which is
;; what lets a frame after an edit draw only the rows whose spec changed (a change to the marks
;; alone included). F0: h, the row's height; th, its text band's (the caret's, the selection's and
;; the marks' height); ul, where its underlines go, from its top. F0b: above, how far below y the
;; text band starts (a line-style's space above; the band's things are drawn from there).
;; comp: on the caret's row while an input method composes, (vector text clause-start clause-len),
;; else #f.
(struct spec (y parts sel caret marks h th ul above comp) #:transparent)

(define view-font (make-font #:size 15 #:family 'swiss))
;; Line spacing in px (UI-DESIGN §1.3, as text%'s Prose and Standard styles had it): prose rows get
;; 4 px more than their text's height, code rows 1.
(define prose-line-spacing 4)
(define code-line-spacing 1)
(define pad-y 12)
(define h-margin 24)      ; when unwrapped, how far past the caret the view scrolls sideways

;; doc: a shared-doc. prose?: wrap at the prose measure, centered (layout.rkt's centered-inset);
;; otherwise wrap? says whether to wrap at the view's width less the normal insets.
;; Every view not yet collected, so a change to the kinds (view-kinds.rkt) reaches them all (VIEW-API-A).
(define live-views (make-weak-hasheq))
(on-view-kinds-changed! (lambda (what) (for ([v (in-list (hash-keys live-views))]) (send v kinds-changed! what))))

(define (text-view-mixin %)
  (class %
    ;; fixed-size: (cons w h) to lay out at that size whatever the canvas's (tests, never shown)
    ;; buffered?: draw into an image at the display's scale, then put it on the canvas in one call
    ;; blit?: on a pure scroll, move the last frame and draw only what came into view
    ;; partial-blit?: after an edit, put only the rows that changed on the canvas. Off by default:
    ;;   it relies on the canvas keeping what it showed (no-autoclear), and on macOS the canvas is
    ;;   sometimes cleared to white between paints, so a click left only the caret's row drawn on a
    ;;   white page (seen live in Dark Mode, 2026-12-14; in Light Mode the white hid it). The whole
    ;;   frame is still drawn only where rows changed (blit? above); only the copy onto the canvas
    ;;   is whole.
    ;; on-key: (key-event -> any): a key with Command, Control or Option the view does not take
    ;;   itself; a true result means it was used. focus-callback: (boolean -> any), focus came or went.
    ;; decorated?: draw every provider's replace decorations by their kind, widgets and text styles
    ;;   (Phase 4, F0); #f draws plain text and folds as before. resource-dir: where paths in the
    ;;   document are relative to (an image preview's), passed to the kinds as ctx's 'resource-dir.
    ;; on-activate: (view -> any), called when an inactive view (a split's other pane, below) is
    ;;   clicked, typed in or focused, before it acts: the document makes it the active view.
    ;; line-spacing: px a row gets beyond its text's height (prose-line-spacing, code-line-spacing),
    ;;   or #f for the layout's leading (1.25 times the text's height). A decorated state in Markdown
    ;;   Source (view-kinds.rkt's state-page-look) takes the code's.
    (init-field doc [font view-font] [prose? #t] [wrap? #t] [fixed-size #f] [buffered? #t] [blit? #t]
                [partial-blit? #f] [on-key #f] [focus-callback #f] [decorated? #f] [resource-dir #f]
                [on-activate #f] [line-spacing #f])
    (super-new)
    (inherit refresh)
    (define (get-client-size)
      (if fixed-size
          (values (car fixed-size) (cdr fixed-size))
          (let-values ([(w h) (send this get-client-size)]) (values w h))))
    (set-shared-doc-views! doc (append (shared-doc-views doc) (list this)))
    (hash-set! live-views this #t)
    ;; The view stops following the document (its tab closed).
    (define/public (detach!) (set-shared-doc-views! doc (remq this (shared-doc-views doc))))

    ;; ---- what the host gives the view (overridden by view.rkt's racket/gui view and the Rally view) ----
    ;; The pointer's cursor: 'ibeam, 'arrow or 'hand.
    (define/public (set-pointer-cursor! sym) (void))
    ;; The modifier keys held now ('command 'control 'shift 'option), or #f where the host can't say.
    (define/public (held-modifiers) #f)
    ;; An input method's composition ended (focus left, a click): the host discards it.
    (define/public (discard-input-method!) (void))
    ;; Where the caret is, for the input method's candidate window.
    (define/public (input-method-caret-at! x y w h) (void))
    (define/public (get-doc) doc)

    ;; ---- splits (E2, TEXT-ENGINE-DESIGN §5.1 point 4): the active view and the others ----
    ;; Several views may show one shared document. The shared state's selection (and Markdown's
    ;; Formatted or Source) is always the active view's, the one last focused. An inactive view keeps
    ;; its own selection (own-sel), mapped through every change, and draws from (view-state): the
    ;; shared state, or with derive, the state as derive makes it from the shared one and its own
    ;; selection (the pane's own Formatted or Source, and what follows its caret). The text, its decorations and fields are the
    ;; shared state's: nothing else is copied. An inactive view never dispatches: on-activate first.
    (define own-sel #f)
    (define derive #f)
    (define derived-of #f) (define derived #f)
    ;; derive: (shared-state own-selection -> state), made once per shared state and selection (a
    ;; decoration that follows the caret, Markdown's inline markup, then follows this pane's).
    ;; Made lazily, when the view draws or is read, not on each change: since-derived holds the change
    ;; sets applied since (newest first), so the text-style runs are carried from the last derived
    ;; state to the next with their composition, as doc-changed! carries an active view's.
    (define derived-sel #f)
    (define since-derived '())
    (define (view-state)
      (define s (shared-doc-state doc))
      (cond
        [(not (and own-sel derive)) s]
        [(and (eq? derived-of s) (eq? derived-sel own-sel)) derived]
        [else
         (define d0 derived)
         (define d1 (derive s own-sel))
         (define cs (reverse since-derived))
         (set! derived d1) (set! derived-of s) (set! derived-sel own-sel) (set! since-derived '())
         (when (and d0 (eq? runs-of d0))
           (keep-runs! d0 d1 (make-transaction d0 #:changes (if (null? cs) '() (changes-compose* (editor-state-length d0) cs)))))
         d1]))
    (define/public (active?) (not own-sel))
    (define/public (get-own-selection) own-sel)     ; an inactive pane's own selection, or #f
    (define/public (get-decorated?) decorated?)
    (define/public (get-view-state) (view-state))   ; the state this view draws (tests)
    ;; The view becomes inactive, keeping sel (a selection) as its own and drawing (derive s sel).
    (define/public (deactivate! sel [derive* #f])
      (set! own-sel sel) (set! derive derive*) (set! derived-of #f) (set! derived #f) (set! since-derived '())
      (invalidate!) (unless fixed-size (refresh)))
    ;; The view becomes active: its own selection, which the document puts in the shared state.
    (define/public (activate!)
      (define sel (or own-sel (editor-state-selection (shared-doc-state doc))))
      (set! own-sel #f) (set! derive #f) (set! derived-of #f) (set! derived #f) (set! since-derived '())
      (invalidate!)
      sel)
    ;; Before an inactive view acts on input: asks the document to make it active. #t when it is
    ;; active then; #f when the document refused (an edit group open), and the input is dropped,
    ;; since an inactive view never dispatches.
    (define (activate-for-input!)
      (when (and own-sel on-activate) (on-activate this))
      (not own-sel))

    (define top 0)               ; the start of the top row
    (define top-px 0)            ; how much of the top row is scrolled off, 0 <= top-px < line-h
    (define left 0)              ; unwrapped only: how far the text is scrolled sideways, px
    (define goal-x #f)           ; up and down keep this x
    (define rows-cache (make-row-index))  ; where each display line's rows start
    (define widths (make-hasheqv))
    (define paint-ms '())        ; newest first

    (define (wrapping?) (or prose? wrap?))
    ;; Wrapping on or off, at the view's width or the prose measure (a Language's choice).
    (define/public (set-wrapping! prose?* wrap?*)
      (set! prose? prose?*) (set! wrap? wrap?*)
      (set! left 0) (set! L-key #f) (set! rows-cache (make-row-index)) (invalidate!) (refresh))
    (define/public (get-left) left)
    (define/public (get-line-spacing) line-spacing)
    (define/public (set-line-spacing! px)
      (unless (eqv? px line-spacing)
        (set! line-spacing px)
        (set! L-key #f) (set! rows-cache (make-row-index)) (invalidate!) (unless fixed-size (refresh))))
    ;; The view's x of position pos: where its character starts on the row that holds it (tests, and
    ;; what asks where text stands: an indent, the measure's inset).
    (define/public (position-x pos)
      (define L (current-layout))
      (+ (- x-inset left) (row-x-of L (row-containing L pos rows-cache) pos)))
    ;; Where the text's left edge is, from the view's (the inset, with any margin the line decorations need).
    (define/public (get-x-inset) (current-layout) x-inset)

    ;; ---- layout, rebuilt when the state or the width changes ----
    (define L #f) (define L-key #f)
    (define x-inset editor-inset-x)
    (define font-widths (make-hasheq))
    (define/public (set-resource-dir! d) (set! resource-dir d) (set! L-key #f) (invalidate!) (refresh))
    ;; Zoom (G1): the view's font changes (the app's text size). Every width measured in the old one
    ;; goes, the layout and the row index are made again, the top stays on the row holding its text,
    ;; and the next frame is drawn whole. A text-style's size is a multiple of this font's, so
    ;; Markdown's headings scale with it.
    (define/public (get-font) font)
    (define/public (set-font! f)
      (unless (eq? f font)
        (set! font f)
        (hash-clear! widths)
        (set! font-widths (make-hasheq))
        (set! L-key #f)
        (set! rows-cache (make-row-index))
        (set! goal-x #f)
        (set! top (row-start (row-containing (current-layout) top rows-cache)))
        (set! top-px 0)
        (invalidate!)
        (unless fixed-size (refresh))))
    ;; After the width changed, the top is moved to the start of the row that now holds it: rows are drawn
    ;; from `top` down, so a top left mid-row (where a narrower width had broken it) would hide the row's start.
    (define (snap-top! L)
      (set! top (row-start (row-containing L top rows-cache)))
      (set! top-px 0))
    (define/public (current-layout)
      (if decorated? (current-decorated-layout) (current-plain-layout)))
    ;; Decorated or not (the document's kind changed: engine-document%'s set-kind!): the layout, the
    ;; text-style runs and the row index are made again, from the state the view draws; the top stays.
    (define/public (set-decorated! d?)
      (unless (eq? (and d? #t) decorated?)
        (set! decorated? (and d? #t))
        (set! runs #f) (set! runs-of #f) (set! runs-where 'all)
        (set! gutter-w 0)
        (set! L-key #f)
        (set! rows-cache (make-row-index))
        (set! goal-x #f)
        (set! top (row-start (row-containing (current-layout) top rows-cache)))
        (set! top-px 0)
        (invalidate!)
        (unless fixed-size (refresh))))
    (define (current-plain-layout)
      (define s (view-state))
      (define-values (w h) (get-client-size))
      (define t (editor-state-text s))
      ;; the folds by value: the fold field gives a new (equal) set after every transaction
      (define folds (if (and L-key (eq? (vector-ref L-key 3) (state-field-ref s fold-field)))
                        (vector-ref L-key 1)
                        (state-folds s)))
      (define visible (+ left w 200))
      (unless (and L-key (eq? (vector-ref L-key 0) t) (equal? (vector-ref L-key 1) folds) (= (vector-ref L-key 2) w)
                   (= (vector-ref L-key 4) visible))
        (define rewrapped? (and L-key (not (= (vector-ref L-key 2) w))))
        (define-values (xi ww)
          (cond [prose? (prose-wrap-width (max w 100) font prose-measure centered-inset)]
                [wrap? (values editor-inset-x (max 40 (- w (* 2 editor-inset-x))))]
                [else (values editor-inset-x #f)]))
        ;; rows move when the width or the folds do (a change to the text maps the index in
        ;; doc-changed!); unwrapped, how far a row is measured changes nothing that is indexed
        (unless (and L-key (equal? (vector-ref L-key 1) folds) (= (vector-ref L-key 2) w))
          (set! rows-cache (make-row-index)))
        (set! x-inset xi)
        (set! L (make-lay t folds font #:wrap ww #:visible visible #:widths widths #:spacing line-spacing))
        (set! L-key (vector t folds w (state-field-ref s fold-field) visible))
        (when rewrapped? (snap-top! L)))
      L)
    ;; Decorated (F0): the layout is rebuilt when the text, the width or any provider's decorations
    ;; change (each provider's set compared by identity, then what the layout reads by value). The
    ;; row index is dropped when the replaced ranges or the text styles move, since rows start
    ;; where those put them; widgets only make a row taller, which the index does not hold.
    (define (current-decorated-layout)
      (define s (view-state))
      (define-values (w h) (get-client-size))
      (define t (editor-state-text s))
      (define sets (map cdr (state-decorations s)))
      (define visible (+ left w 200))
      (unless (and L-key (eq? (vector-ref L-key 0) t) (= (vector-ref L-key 2) w) (= (vector-ref L-key 4) visible)
                   (= (length sets) (length (vector-ref L-key 3))) (andmap eq? sets (vector-ref L-key 3)))
        (define rewrapped? (and L-key (not (= (vector-ref L-key 2) w))))
        (define-values (folds specs) (state-replaces s))
        (define styles (current-runs s))
        (define wids (state-widgets s))
        (define lines (state-line-decorations s))
        ;; F0b: the left margin the line decorations draw in (a gutter, labels), inside the inset:
        ;; the text moves right, and narrows, only when the inset is too small to hold it
        (define-values (gw lw) (line-margins lines font))
        (set! gutter-w gw)
        (define need (+ (if (> gw 0) (+ gw margin-gap) 0) (if (> lw 0) (+ lw margin-gap) 0) (if (or (> gw 0) (> lw 0)) margin-gap 0)))
        ;; Markdown Source: the measure kept, at the normal inset; the code's line spacing
        (define source? (eq? (state-page-look s) 'source))
        (define spacing (if (and source? line-spacing) code-line-spacing line-spacing))
        (define-values (xi0 ww0)
          (cond [(and prose? source?)
                 (let-values ([(xi ww) (prose-wrap-width (max w 100) font prose-measure centered-inset)])
                   (values editor-inset-x ww))]
                [prose? (prose-wrap-width (max w 100) font prose-measure centered-inset)]
                [wrap? (values editor-inset-x (max 40 (- w (* 2 editor-inset-x))))]
                [else (values editor-inset-x #f)]))
        (define xi (if (>= xi0 need) xi0 need))
        (define ww (and ww0 (if (> xi xi0) (max 40 (min ww0 (- w xi editor-inset-x))) ww0)))
        ;; the rows move when the replaced ranges or the text styles do, or the width: the index goes.
        ;; Styles kept by mapping (runs-where a list) moved only on the lines an edit touched, which the
        ;; index has dropped already (doc-changed!), and where a provider restyled, dropped here
        (cond
          [(not (and L-key (= (vector-ref L-key 2) w) (eqv? (vector-ref L-key 5) ww)
                     (equal? (car (vector-ref L-key 1)) folds)
                     (or (list? runs-where) (text-style-runs=? (cdr (vector-ref L-key 1)) styles))))
           (set! rows-cache (make-row-index))]
          [(list? runs-where)
           (for ([wn (in-list runs-where)]) (row-index-drop! rows-cache (car wn) (cdr wn)))])
        (set! runs-where '())
        (set! x-inset xi)
        (set! L (make-lay t folds font #:wrap ww #:visible visible #:widths widths #:font-widths font-widths
                          #:spacing spacing
                          #:specs specs #:styles styles #:widgets wids #:lines lines
                          #:line-layouts (state-line-layout-sets s)
                          #:ctx (hasheq 'resource-dir resource-dir 'font font)))
        (set! L-key (vector t (cons folds styles) w sets visible ww))
        (when rewrapped? (snap-top! L)))
      L)
    ;; F0b: the text-style runs, kept from transaction to transaction (doc-changed!) by mapping them
    ;; through each edit (layout.rkt's text-style-runs-update), swept whole only for a state they were
    ;; not kept for. runs-where: where the last update swept again, or 'all.
    (define gutter-w 0)
    (define runs #f) (define runs-of #f) (define runs-where 'all)
    (define (current-runs s)
      (unless (eq? runs-of s)
        (set! runs (state-text-styles s)) (set! runs-of s) (set! runs-where 'all))
      runs)
    (define/public (keep-runs! old new tr)
      (when (and decorated? runs (eq? runs-of old))
        (define-values (r where) (text-style-runs-update runs old new tr))
        (set! runs r) (set! runs-of new)
        ;; where earlier updates swept, not yet read by a layout, moves with this edit
        (define c (transaction-changes tr))
        (set! runs-where (if (or (eq? where 'all) (eq? runs-where 'all))
                             'all
                             (append where (for/list ([wn (in-list runs-where)])
                                             (cons (changes-map-pos c (car wn) #:side 'before)
                                                   (changes-map-pos c (cdr wn) #:side 'after))))))))
    ;; the runs as a sorted vector of (vector from to style), for tests
    (define/public (current-text-styles) (text-style-runs->vector (current-runs (view-state))))
    ;; A kind was registered or unregistered (view-kinds.rkt; VIEW-API-A): what was measured or drawn by
    ;; the old one goes, and the next paint lays out and draws the whole view again, as a line spacing
    ;; change does. what: 'kinds, or 'style-source (the text-style runs are swept again too). Only flags
    ;; are set here, so several changes in a row cost one layout.
    (define/public (kinds-changed! what)
      (when (eq? what 'style-source) (set! runs #f) (set! runs-of #f) (set! runs-where 'all))
      (set! L-key #f)
      (set! rows-cache (make-row-index))
      (invalidate!)
      (unless fixed-size (refresh)))
    (define (line-h) (lay-line-h (current-layout)))
    ;; The rows from the top whose tops are above h (the view's height): each row as tall as it is.
    (define/public (visible-rows [h (let-values ([(w h) (get-client-size)]) h)])
      (define L (current-layout))
      (let loop ([p top] [y (- pad-y top-px)] [acc '()])
        (if (or (not p) (>= y h))
            (reverse acc)
            (let ([r (layout-row L p)]) (loop (row-next r) (+ y (row-h r)) (cons r acc))))))

    (define/public (get-top) top)
    (define/public (get-top-px) top-px)
    (define/public (paint-times) (reverse paint-ms))
    (define/public (clear-paint-times!) (set! paint-ms '()))
    (define (main-range) (selection-main (or own-sel (editor-state-selection (shared-doc-state doc)))))
    (define (caret) (sel-range-head (main-range)))
    (define/public (get-caret) (caret))
    (define/public (get-selection) (let ([m (main-range)]) (values (sel-range-from m) (sel-range-to m))))
    (define (text-len) (editor-state-length (shared-doc-state doc)))

    ;; ---- an input method's composition (ui/input-method.rkt): drawn at the caret, not in the text ----
    (define comp "") (define comp-sel (cons 0 0))
    (define/public (composition-changed! text start len)
      (set! comp text) (set! comp-sel (cons start len))
      (damage!) (unless fixed-size (refresh)))
    (define/public (get-composition) comp)
    (define (end-composition!)
      (when (positive? (string-length comp))
        (discard-input-method!)
        (composition-changed! "" 0 0)))

    ;; ---- painting ----
    (define (row-parts L r) (layout-row-parts L r font gutter-w))
    (define (draw-row-parts! g parts x y lh ink quiet [dy (lay-text-dy (current-layout))])
      (paint-row-parts! g parts x y lh ink quiet dy font resource-dir))

    ;; Paints the view, or only the rows that reach into the band from y0 to y1, whole: never
    ;; under a clip, because racket/draw renders text that a clip cuts differently (even inside
    ;; the clip), so a frame made of bands would not match the frame drawn whole.
    (define/public (paint-to g w h #:band [band #f])
      (define specs (frame-specs h))
      (if band (paint-rows g w specs (car band) (cdr band)) (paint-rows g w specs 0 h)))

    ;; What each row in a frame h px tall draws (see spec), laid out once.
    (define (frame-specs h)
      (define L (current-layout))
      (define lh (lay-line-h L))
      (define main (main-range))
      (define-values (sf st) (values (sel-range-from main) (sel-range-to main)))
      (define c (caret))
      (define rows (visible-rows h))
      (define marks (visible-marks* L rows))
      ;; the current match: the selection is exactly on a mark of a kind drawn as current (Find's matches);
      ;; it is drawn as that mark, not as a selection. Only such kinds: a word selected exactly on a
      ;; misspelling (or an extension's mark) is still drawn selected.
      (define current? (and (< sf st) (for/or ([m (in-list marks)]) (and (= (car m) sf) (= (cadr m) st) (current-mark-spec? (caddr m))))))
      (for/fold ([acc '()] [y (- pad-y top-px)] #:result (reverse acc)) ([r (in-list rows)])
        (define r-end (or (row-next r) (text-length (lay-text L))))
        (define sel (and (not current?) (span L r r-end sf st)))
        ;; the caret: on this row when it is between the row's start and the next row's
        (define cx (and (>= c (row-start r)) (or (not (row-next r)) (< c (row-next r)))
                        (row-x-of L r c)))
        (define cm (and cx (positive? (string-length comp)) (vector comp (car comp-sel) (cdr comp-sel))))
        (when cx (input-method-caret-at! (+ (- x-inset left) cx) (+ y (row-above r)) 2 (row-text-h r)))
        (values (cons (spec y (row-parts L r) (and (not cm) sel) cx (mark-spans L r r-end marks sf st) (row-h r) (row-text-h r) (row-ul L r font) (row-above r) cm) acc)
                (+ y (row-h r)))))
    (define (visible-marks* L rows) (visible-marks (view-state) L rows))
    (define (paint-rows g w specs y0 y1)
      (define ink (token 'text))
      (define quiet (token 'text-2))
      (define x0 (- x-inset left))
      (define rows (filter (lambda (sp) (and (< (spec-y sp) y1) (> (+ (spec-y sp) (spec-h sp)) y0))) specs))
      (gfx-set-smoothing! g 'aligned)
      ;; the ground under the rows drawn: from the first one's top to the last one's bottom
      (define g0 (if (pair? rows) (min y0 (spec-y (car rows))) y0))
      (define g1 (if (pair? rows) (max y1 (+ (spec-y (last rows)) (spec-h (last rows)))) y1))
      (fill-rect! g (token 'surface) 0 g0 w (- g1 g0))
      (for ([sp (in-list rows)])
        (define y (+ (spec-y sp) (spec-above sp)))   ; the text band's top
        (define lh (spec-th sp))
        (define sel (spec-sel sp))
        (define-values (under over) (partition under-part? (spec-parts sp)))
        (unless (null? under) (draw-row-parts! g under x0 y lh ink quiet))   ; a code box, under all
        (paint-marks! g (spec-marks sp) x0 y lh)
        (when sel (fill-rect! g (token 'selection) (+ x0 (car sel)) y (- (cdr sel) (car sel)) lh))
        (draw-row-parts! g over x0 y lh ink quiet)
        (paint-underlines! g (spec-marks sp) x0 y (spec-ul sp) (spec-th sp))
        (cond
          [(spec-comp sp) (paint-composition! g (spec-comp sp) (+ x0 (spec-caret sp)) y lh ink font (lay-text-dy (current-layout)))]
          [(spec-caret sp) (fill-rect! g ink (+ x0 (spec-caret sp)) y 2 lh)]))
      ;; the top inset stays the ground: rows scroll under it; so does the left one when scrolled
      (fill-rect! g (token 'surface) 0 0 w pad-y)
      (when (> left 0) (fill-rect! g (token 'surface) 0 0 (min x-inset w) (max y1 pad-y))))

    ;; ---- the frame ----
    ;; The image is two rows taller than the view, so that no row the view shows is cut by the
    ;; image's edge: racket/draw renders a row of text that an edge (or a clip) cuts differently
    ;; from the same row whole, so a moved frame would not match one drawn whole.
    ;; The view is drawn into an image at the display's scale, then put on the canvas in one call.
    ;; `shift` says what changed since the last frame:
    ;;   a number: only the scroll position, by that many px. The last frame is moved by that much
    ;;     into the other image, and only the rows that came into view (and the top inset) drawn.
    ;;   'damage: the text, the selection or the scroll (an edit, a caret move). The last frame is
    ;;     copied, and only the rows whose spec differs from the last frame's at the same y drawn:
    ;;     a keystroke at the end of a line draws that row, not the view.
    ;;   #f: anything else (a size, the appearance, a sideways scroll, invalidate!): the whole
    ;;     frame is drawn.
    (define frames (vector #f #f)) (define frame-key #f)
    (define shift #f)
    (define last-specs #f)       ; y -> the spec drawn there in the last frame
    (define last-kind #f)        ; how the last frame was made: 'whole, 'moved or the rows drawn
    (define/public (last-frame-kind) last-kind)
    (define last-dirty '())      ; (y . h) of the rows the last frame drew, when it drew rows
    (define last-hs (hash))      ; y -> the height of the row drawn there in the last frame
    (define/public (render-frame w h scale)
      (define lh (line-h))
      ;; decorated: rows may be taller (a heading); the margin covers one three times a line's height
      (define H (+ h (* (if decorated? 6 2) lh)))
      (define key (list w H scale current-appearance left))
      (unless (equal? frame-key key)
        (unless (and frame-key (equal? (take frame-key 3) (take key 3)))
          (set! frames (vector (make-image (max 1 w) (max 1 H) #:scale scale #:opaque? #t)
                               (make-image (max 1 w) (max 1 H) #:scale scale #:opaque? #t))))
        (set! frame-key key)
        (set! shift #f))
      (define old (vector-ref frames 0))
      (define new (vector-ref frames 1))
      (define g (image-gfx new))
      (define specs (frame-specs H))
      (cond
        [(and blit? (number? shift) (< (abs shift) (- h pad-y lh)))
         ;; the last frame, moved; then the rows that came into view (and the top inset)
         (draw-image! g old 0 (- shift))
         (set! last-kind 'moved)
         (if (>= shift 0)
             (paint-rows g w specs (- H shift) H)
             (paint-rows g w specs 0 (+ pad-y (- shift))))
         ;; decorated: moved down, the row the image's bottom edge now cuts was cut elsewhere (or
         ;; not at all) in the last frame, and racket/draw draws a cut row differently: drawn again
         ;; where it is, as a whole frame draws it. Rows that tall (a picture, a heading) reach from
         ;; the margin into view on the next scroll
         (when (and decorated? (< shift 0)) (paint-rows g w specs (- H 1) H))]
        [(and blit? (eq? shift 'damage) last-specs (dirty-rows specs))
         => (lambda (dirty)
              ;; the last frame; then each row whose spec changed, and where a row was and is no more
              (draw-image! g old 0 0)
              (set! last-kind (length dirty))
              (define hs (for/hash ([sp (in-list specs)]) (values (spec-y sp) (spec-h sp))))
              (set! last-dirty (for/list ([y (in-list dirty)]) (cons y (hash-ref hs y (lambda () (hash-ref last-hs y lh))))))
              (for ([yh (in-list last-dirty)]) (paint-rows g w specs (car yh) (+ (car yh) (cdr yh)))))]
        [else (set! last-kind 'whole) (paint-rows g w specs 0 H)])
      (set! last-specs (for/hash ([sp (in-list specs)]) (values (spec-y sp) sp)))
      (set! last-hs (for/hash ([sp (in-list specs)]) (values (spec-y sp) (spec-h sp))))
      (vector-set! frames 0 new)
      (vector-set! frames 1 old)
      (set! shift 0)
      new)
    (define/public (invalidate!) (set! shift #f))
    ;; The light or dark appearance changed: the next frame is drawn whole, in the new colors.
    (define/public (appearance-changed!) (invalidate!) (refresh))
    ;; The ys of the rows whose spec differs from the last frame's at the same y, and where a row
    ;; was and is no more; or #f past max-dirty-rows, when the view scrolled under the edit (a
    ;; keystroke that wraps onto a new last row moves every row up): then one whole frame, drawn
    ;; and put on the canvas in one call, is cheaper than many rows each put there on its own.
    (define max-dirty-rows 6)
    (define (dirty-rows specs)
      (define now (for/hash ([sp (in-list specs)]) (values (spec-y sp) sp)))
      (define dirty
        (remove-duplicates
         (append (for/list ([sp (in-list specs)]
                            #:unless (equal? sp (hash-ref last-specs (spec-y sp) #f)))
                   (spec-y sp))
                 (for/list ([y (in-hash-keys last-specs)] #:unless (hash-ref now y #f)) y))))
      (and (<= (length dirty) max-dirty-rows) (sort dirty <)))
    ;; the text, the selection or the scroll changed: unless the frame is to be drawn whole already
    (define (damage!) (when shift (set! shift 'damage)))

    ;; Draws the view on cg, the host's surface for it (a canvas's, or a Rally element's).
    (define/public (paint-on! cg)
      (define t0 (current-inexact-milliseconds))
      (define-values (w h) (get-client-size))
      (cond
        [(not buffered?) (paint-to cg w h)]
        [else
         (define img (render-frame w h (gfx-backing-scale cg)))
         ;; the canvas keeps what it showed (no-autoclear), so after an edit only the rows the
         ;; frame drew are put on it: the copy onto the canvas, not the drawing, is most of a
         ;; frame's time at 2x (§8, Phase 2)
         (if (and partial-blit? (exact-integer? last-kind))
             (let ()
               (for ([yh (in-list last-dirty)] #:when (< (car yh) h))
                 (define y0 (max 0 (car yh)))
                 (define y1 (min h (+ (car yh) (cdr yh))))
                 (draw-image! cg img 0 y0 #:part (list 0 y0 w (- y1 y0))))
               (draw-image! cg img 0 0 #:part (list 0 0 w pad-y)))
             (draw-image! cg img 0 0))])
      (set! paint-ms (cons (- (current-inexact-milliseconds) t0) paint-ms)))

    ;; ---- scrolling ----
    ;; dy px down (negative: up), a row at a time underneath.
    (define/public (scroll-by! dy)
      (define L (current-layout))
      (define px0 top-px)
      (set! top-px (+ top-px dy))
      ;; moved: how far the top row's start moved down the page, the heights of the rows passed
      (define moved
        (let loop ([moved 0])
          (cond
            [(>= top-px (row-h (layout-row L top)))
             (define r (layout-row L top))
             (define next (row-next r))
             (cond [next (set! top next) (set! top-px (- top-px (row-h r))) (loop (+ moved (row-h r)))]
                   [else (set! top-px 0) moved])]
            [(< top-px 0)
             (define prev (row-before L top rows-cache))
             (cond [prev (set! top (row-start prev)) (set! top-px (+ top-px (row-h prev))) (loop (- moved (row-h prev)))]
                   [else (set! top-px 0) moved])]
            [else moved])))
      ;; how far the content actually moved, for the next frame's blit
      (when (number? shift) (set! shift (+ shift moved (- top-px px0)))))

    ;; Unwrapped only: dx px right (negative: left), never before the start. A sideways move is
    ;; drawn as a whole frame (the blit only moves the frame up and down).
    (define/public (scroll-x-by! dx)
      (unless (wrapping?)
        (define new (max 0 (+ left dx)))
        (unless (= new left) (set! left new) (invalidate!))))

    ;; Brings the caret's row into view, scrolling by rows; unwrapped, sideways too.
    (define/public (show-caret!)
      (damage!)
      (define L (current-layout))
      (define cr (row-containing L (caret) rows-cache))
      (define-values (w h) (get-client-size))
      (define lh (lay-line-h L))
      ;; the rows that count as shown: from the top, each whose bottom is a line's height above the
      ;; view's (the first always), counted from the top inset as if the top were not scrolled
      (define (shown? target)
        (let loop ([p top] [y pad-y] [first? #t])
          (and p
               (let ([r (layout-row L p)])
                 (and (or first? (<= (+ y (row-h r) lh) h))
                      (or (= (row-start r) target) (loop (row-next r) (+ y (row-h r)) #f)))))))
      (cond
        [(< (row-start cr) top) (set! top (row-start cr)) (set! top-px 0)]
        [(not (shown? (row-start cr)))
         ;; below: put it on the last whole row, counting back from it while the rows above fit
         (set! top (row-start cr)) (set! top-px 0)
         (let loop ([room (- h pad-y lh (row-h cr))])
           (define prev (row-before L top rows-cache))
           (when (and prev (<= (row-h prev) room))
             (set! top (row-start prev))
             (loop (- room (row-h prev)))))]
        [else (void)])
      (unless (wrapping?)
        (define cx (row-x-of L cr (caret)))
        (define room (max 40 (- w (* 2 x-inset))))
        (define new
          (cond [(< cx left) (max 0 (- cx h-margin))]
                [(> cx (+ left room)) (+ (- cx room) h-margin)]
                [else left]))
        (unless (= new left) (set! left new) (invalidate!))))

    ;; ---- editing ----
    (define (dispatch! changes sel #:event [event 'typing])
      (doc-dispatch! doc (make-transaction (shared-doc-state doc) #:changes changes #:selection sel
                                           #:annotations (list (cons user-event-annotation event)
                                                               (cons time-annotation (current-inexact-milliseconds))))))

    ;; Types str over the selection; the caret ends after it. event: what history groups by.
    (define/public (insert-string! str #:event [event 'typing])
      (define m (main-range))
      (define from (sel-range-from m))
      (or (planned! 'insert from (sel-range-to m) str event)
          (dispatch! (list (list from (sel-range-to m) str)) (selection-cursor (+ from (string-length str))) #:event event)))
    ;; The kind's planners' edits (edit-planners.rkt), dispatched: #f when they have none; a refusal does nothing.
    (define (planned! op from to str event)
      (define plan (plan-edit (state-kind (shared-doc-state doc)) (shared-doc-state doc) op (list (cons from to)) str))
      (cond
        [(not plan) #f]
        [(eq? plan 'refused) #t]
        [else (dispatch! (car plan) (selection-cursor (cadr plan)) #:event event) #t]))

    (define/public (set-caret! pos)
      (set! goal-x #f)
      (doc-dispatch! doc (make-transaction (shared-doc-state doc) #:selection (selection-cursor pos))))
    ;; Selects from anchor to head (the caret's end).
    (define/public (set-selection! anchor head)
      (define len (text-len))
      (doc-dispatch! doc (make-transaction (shared-doc-state doc)
                                           #:selection (selection-single (max 0 (min len anchor)) (max 0 (min len head))))))
    ;; Moves the caret to pos, or with extend? the selection's head, its anchor staying.
    (define (move-to! pos extend?)
      (if extend? (set-selection! (sel-range-anchor (main-range)) pos) (set-caret! pos)))

    (define/public (select-all!) (set-selection! 0 (text-len)))

    ;; The selected text, or "".
    (define/public (selected-text)
      (define m (main-range))
      (if (sel-range-empty? m) "" (text-ref-string (editor-state-text (shared-doc-state doc)) (sel-range-from m) (sel-range-to m))))
    (define/public (copy! [time 0])
      (define s (selected-text))
      (unless (string=? s "")
        (define m (main-range))
        (define shown (kind-copy-filter (state-kind (shared-doc-state doc)) (shared-doc-state doc) (sel-range-from m) (sel-range-to m)))
        ((view-clipboard-writer) (or shown s) time)
        (kind-copied! (state-kind (shared-doc-state doc))))
      s)
    (define/public (cut! [time 0])
      (define s (copy! time))
      (unless (string=? s "") (delete-selection!)))
    (define/public (paste!)
      (define t0 ((view-clipboard-reader)))
      (define t (and (string? t0) (kind-paste-filter (state-kind (shared-doc-state doc)) (shared-doc-state doc) t0)))
      (when (and (string? t) (not (string=? t "")))
        (insert-string! (regexp-replace* #rx"\r\n?" t "\n") #:event 'paste)
        (show-caret!)))
    (define/public (delete-selection!)
      (define m (main-range))
      (unless (sel-range-empty? m)
        (delete-range! (sel-range-from m) (sel-range-to m))))
    (define (delete-range! from to)
      (or (planned! 'range from to "" 'delete)
          (dispatch! (list (list from to "")) (selection-cursor from) #:event 'delete)))

    ;; Undo and Redo, through the state's history; #f when there is nothing to undo (or redo).
    (define/public (undo!)
      (define tr (undo-transaction (shared-doc-state doc)))
      (and tr (doc-dispatch! doc tr) (begin (show-caret!) #t)))
    (define/public (redo!)
      (define tr (redo-transaction (shared-doc-state doc)))
      (and tr (doc-dispatch! doc tr) (begin (show-caret!) #t)))

    (define/public (doc-changed! old new tr)
      (damage!)
      ;; keep the top on the same text: map it through the change, then back to its row's start
      (define c (transaction-changes tr))
      (when (and own-sel (not (changes-empty? c))) (set! own-sel (selection-map own-sel c)))
      ;; the text-style runs follow the state drawn: for an inactive view with derive, carried when it
      ;; is next derived (view-state), with the changes gathered here
      (cond
        [(and own-sel derive) (when (and derived (not (changes-empty? c))) (set! since-derived (cons c since-derived)))]
        [else (keep-runs! old new tr)])
      (unless (changes-empty? c)
        (row-index-map! rows-cache c)
        (define mapped (changes-map-pos c top #:side 'before))
        (set! top (row-start (row-containing (current-layout) mapped rows-cache))))
      (unless fixed-size (refresh)))

    (define (move-vertical! dir extend? [rows 1])
      (define L (current-layout))
      (define r0 (row-containing L (caret) rows-cache))
      (define x (or goal-x (row-x-of L r0 (caret))))
      (define target
        (for/fold ([r r0]) ([i (in-range rows)])
          (or (if (> dir 0)
                  (and (row-next r) (layout-row L (row-next r)))
                  (row-before L (row-start r) rows-cache))
              r)))
      (cond
        [(not (eq? target r0)) (move-to! (caret-stop (view-state) (row-pos-at L target x) dir) extend?)]
        ;; already on the first (or last) row: to the start (or end), as text fields do
        [else (move-to! (if (> dir 0) (text-len) 0) extend?)])
      (set! goal-x x))

    (define (page-rows)
      (define-values (w h) (get-client-size))
      (max 1 (sub1 (exact-floor* (/ (- h pad-y) (line-h))))))

    ;; A key, by its code (a char or a symbol, as key-event%'s get-key-code): extend? keeps the
    ;; selection's anchor (Shift); by: 'char, 'word (Option) or 'line (Command), what an arrow
    ;; moves over. #t when the view took the key.
    (define/public (handle-key! code #:extend? [extend? #f] #:by [by 'char])
      (define L (current-layout))
      (define c (caret))
      (define len (text-length (lay-text L)))
      (define t (lay-text L))
      (define m (main-range))
      (define (vertical? k) (memq k '(up down prior next)))
      (define (selected?) (not (sel-range-empty? m)))
      (define (line-start p) (row-start (row-containing L p rows-cache)))
      (define (line-end p) (let ([r (row-containing L p rows-cache)])
                             (if (row-next r) (sub1 (row-next r)) len)))
      ;; where the caret stops (caret-stops.rkt: hidden markup is passed over, never stopped in)
      (define s (view-state))
      (define (stop p dir) (caret-stop s p dir))
      (define (char-step p dir)
        (define q (move-char L p dir))
        ;; a fold goes whole (move-char); otherwise one visible character
        (if (and (not (= (abs (- q p)) 1)) (not (= q p))) q (visible-step s p dir)))
      (define (word-step p dir)
        (let loop ([q p] [n 0])
          (define r (word-boundary t q dir))
          (define st (stop r dir))
          (if (and (= st p) (not (= r q)) (< n 50)) (loop r (add1 n)) st)))
      (unless (vertical? code) (set! goal-x #f))
      (define taken
        (case code
          [(left)
           (cond [(and (selected?) (not extend?) (eq? by 'char)) (set-caret! (sel-range-from m))]
                 [else (move-to! (case by [(word) (word-step c -1)] [(line) (stop (line-start c) 1)] [else (char-step c -1)])
                                 extend?)])
           #t]
          [(right)
           (cond [(and (selected?) (not extend?) (eq? by 'char)) (set-caret! (sel-range-to m))]
                 [else (move-to! (case by [(word) (word-step c 1)] [(line) (stop (line-end c) -1)] [else (char-step c 1)])
                                 extend?)])
           #t]
          [(up) (if (eq? by 'line) (move-to! (stop 0 1) extend?) (move-vertical! -1 extend?)) #t]
          [(down) (if (eq? by 'line) (move-to! (stop len -1) extend?) (move-vertical! 1 extend?)) #t]
          [(prior) (move-vertical! -1 extend? (page-rows)) #t]
          [(next) (move-vertical! 1 extend? (page-rows)) #t]
          [(home) (move-to! (stop (if (eq? by 'line) 0 (line-start c)) 1) extend?) #t]
          [(end) (move-to! (stop (if (eq? by 'line) len (line-end c)) -1) extend?) #t]
          [(#\backspace)
           (cond
             [(selected?) (delete-selection!)]
             [(> c 0)
              (case by
                ;; to the line's text start: after its hidden prefix (`## `, `- `), as Home goes
                [(word line) (define p (if (eq? by 'word) (visible-word-boundary s c -1) (stop (line-start c) 1)))
                             ;; nothing that shows there (hidden markup at the note's start): nothing
                             (when (and (< p c) (for/or ([q (in-range p c)]) (not (hidden-at s q)))) (delete-range! p c))]
                [else
                 (define q (move-char L c -1))       ; a fold goes whole
                 (cond
                   [(< (- c q) 1) (void)]
                   [(> (- c q) 1) (dispatch! (list (list q c "")) (selection-cursor q) #:event 'delete)]
                   [(planned! 'backward c c "" 'delete) (void)]
                   [else
                    ;; the visible character before the caret, never a hidden one
                    (define p (visible-before s c))
                    (when (>= p 0) (dispatch! (list (list p (add1 p) "")) (selection-cursor p) #:event 'delete))])])])
           #t]
          [(#\rubout #\nul delete)
           (cond
             [(selected?) (delete-selection!)]
             [(< c len)
              (cond
                [(eq? by 'word) (define p (visible-word-boundary s c 1))
                                (when (and (> p c) (for/or ([q (in-range c p)]) (not (hidden-at s q)))) (delete-range! c p))]
                [else
                 (define q (move-char L c 1))
                 (cond
                   [(> (- q c) 1) (dispatch! (list (list c q "")) (selection-cursor c) #:event 'delete)]
                   [(planned! 'forward c c "" 'delete) (void)]
                   [else
                    (define p (visible-after s c))
                    (when (< p len) (dispatch! (list (list p (add1 p) "")) (selection-cursor c) #:event 'delete))])])])
           #t]
          [(#\return #\newline numpad-enter) (insert-string! "\n") #t]
          [(wheel-up) (scroll-by! (* -3 (line-h))) #t]
          [(wheel-down) (scroll-by! (* 3 (line-h))) #t]
          [(wheel-left) (scroll-x-by! (* -3 (line-h))) #t]
          [(wheel-right) (scroll-x-by! (* 3 (line-h))) #t]
          [else
           (cond
             [(and (char? code) (or (char-graphic? code) (char=? code #\space) (char=? code #\tab)))
              (insert-string! (string code))
              #t]
             [else #f])]))
      (when (and taken (not (memq code '(wheel-up wheel-down wheel-left wheel-right)))) (show-caret!))
      taken)

    ;; What a key event does: Command, Control and Option with an arrow (or Option with Delete)
    ;; move by word or line here, except Option with Up or Down, which on-key may take; any other key
    ;; with Command or Control, and Return and Tab, go to on-key first.
    (define/public (handle-key-event! e)
      (define code (send e get-key-code))
      (define cmd? (send e get-meta-down))
      (define ctrl? (send e get-control-down))
      (define alt? (send e get-alt-down))
      (define shift? (send e get-shift-down))
      (define moving? (memq code '(left right up down home end prior next #\backspace #\rubout delete)))
      (cond
        [(eq? code 'release) #f]
        ;; Option with Up or Down: a Language may bind it (Markdown's Move Section Up and Down);
        ;; on-key first, and the line move when nothing is bound
        [(and alt? (not ctrl?) (not cmd?) (memq code '(up down)) on-key (on-key e)) #t]
        [(and moving? (not ctrl?))
         (handle-key! code #:extend? shift? #:by (cond [cmd? 'line] [alt? 'word] [else 'char]))]
        [(or cmd? ctrl? (and alt? (not (char? code))) (and (symbol? code) (not (memq code '(wheel-up wheel-down wheel-left wheel-right numpad-enter)))))
         (and on-key (on-key e))]
        ;; Return and Tab go to on-key first, as text%'s keymap takes them (Newline and Indent,
        ;; Insert Indent); typed here when on-key does not take them
        [(and on-key (memv code '(#\return #\tab)) (on-key e)) #t]
        [else (handle-key! code #:extend? shift?)]))

    (define/override (on-char e)
      ;; a key activates an inactive pane; the wheel only scrolls it
      (when (or (memq (send e get-key-code) '(wheel-up wheel-down wheel-left wheel-right release))
                (activate-for-input!))
        (when (handle-key-event! e) (refresh)))
      ;; Shift or Control pressed or released with the pointer still (Cocoa sends those as key
      ;; events; Command it does not: mods-timer polls for it)
      (when (and hover-xy (not (equal? (event-mods e) hover-mods))) (hover! hover-xy (event-mods e))))

    (define/override (on-focus on?)
      (unless on? (end-composition!))
      (when on? (activate-for-input!))
      (when focus-callback (focus-callback on?)))

    ;; ---- the mouse ----
    ;; A click places the caret (with Shift, extends the selection); a drag selects, scrolling
    ;; when it leaves the view; a double click selects a word, a triple click the line.
    (define drag-anchor #f)
    (define drag-unit 'char)
    (define last-click-time 0) (define last-click-xy '(-100 . -100)) (define clicks 0)
    ;; F0b: the pointer's cursor, the I-beam unless the hover handler or the gutter says otherwise
    (define shown-cursor #f)
    (define (show-cursor! sym)
      (unless (eq? sym shown-cursor)
        (set! shown-cursor sym)
        (set-pointer-cursor! sym)))
    (define hover-xy #f) (define hover-mods '())
    (define region-hovers '())   ; the hover actions of the ranges the pointer was last over
    (define (hover! xy mods)
      (set! hover-xy xy) (set! hover-mods mods)
      ;; an inactive view (a split's other pane) asks no hover handler: a handler may dispatch (a
      ;; heading's triangle), and an inactive view never does
      (define pos (and xy (not own-sel) (position-at (car xy) (cdr xy))))
      (define regions (if pos (region-actions (shared-doc-state doc) pos 'hover) '()))
      (define handlers (if (and decorated? (not own-sel)) hover-handlers '()))
      ;; a range the pointer has left hears #f, as every handler does when the pointer leaves the view
      (for ([f (in-list region-hovers)] #:unless (memq f regions)) (call-handler "hover" f this #f mods))
      (set! region-hovers regions)
      (if (and xy (or (pair? regions) (pair? handlers))) (start-mods-timer!) (stop-mods-timer!))
      ;; every one is called; the first cursor wins
      (define c (for/fold ([c #f]) ([f (in-list (append regions handlers))])
                  (define r (call-handler "hover" f this pos mods))
                  (or c r)))
      (define-values (gsp gpos) (if xy (gutter-at (car xy) (cdr xy)) (values #f #f)))
      (show-cursor! (cond [(memq c '(hand arrow ibeam)) c] [gsp 'arrow] [else 'ibeam])))
    ;; Cocoa reports no key event when Command alone is pressed or released (racket/gui's
    ;; flagsChanged: makes key events of Shift and Control only), so while the pointer is in a
    ;; decorated view with a hover handler the modifiers are polled, and the handler asked again
    ;; when they change: a link's pointing hand comes and goes with Command, the pointer still.
    (define mods-timer #f)
    (define (start-mods-timer!)
      (unless mods-timer
        (let tick ()
          (set! mods-timer (call-after 100 (lambda () (when mods-timer (poll-mods!) (when mods-timer (tick)))))))))
    (define (stop-mods-timer!)
      (when mods-timer (mods-timer) (set! mods-timer #f)))
    (define (poll-mods!)
      (cond
        [(or (not hover-xy) (not (send this is-shown?))) (stop-mods-timer!)]
        [(held-modifiers)
         => (lambda (mods) (unless (equal? mods hover-mods) (hover! hover-xy mods)))]
        [else (stop-mods-timer!)]))
    (show-cursor! 'ibeam)
    (define/public (get-pointer-cursor) shown-cursor)   ; the cursor's symbol (tests)
    (define/public (position-at x y)
      (define-values (pos sg) (hit-at x y))
      pos)
    ;; The row at the view's y (the first above it, the last below it) and its top, counted as yy
    ;; is (from the top inset, the top row's hidden part included): (values row top), or (values #f 0).
    (define (row-at-y y)
      (define yy (- (+ y top-px) pad-y))
      (let loop ([rs (visible-rows)] [ry 0])
        (cond [(null? rs) (values #f 0)]
              [(or (null? (cdr rs)) (< yy (+ ry (row-h (car rs))))) (values (car rs) ry)]
              [else (loop (cdr rs) (+ ry (row-h (car rs))))])))
    ;; What is at (x, y): the position nearest it, and the replaced range's seg under it (in its
    ;; row's text band) or #f.
    (define/public (hit-at x y)
      (define L (current-layout))
      (define yy (- (+ y top-px) pad-y))
      (define-values (r r-y) (row-at-y y))
      (cond
        [(not r) (values 0 #f)]
        [else
         (define rx (- (+ x left) x-inset))
         (define by (+ r-y (row-above r)))      ; the text band's top
         (define sg (and (<= by yy (+ by (row-text-h r)))
                         (for/first ([s (in-list (row-segs r))]
                                     #:when (and (eq? (seg-kind s) 'fold) (<= (seg-x s) rx (+ (seg-x s) (seg-w s)))))
                           s)))
         (values (caret-stop (view-state) (row-pos-at L r rx) 1) sg)]))
    ;; A click on a replaced range whose kind takes clicks (a checkbox, a fold's chip): its click
    ;; result (view-kinds.rkt), dispatched as one transaction. #t if it took the click.
    (define/public (click-replace! sg)
      (define sp (seg-font sg))
      (define k (and decorated? sp (replace-kind-of sp)))
      (define s (shared-doc-state doc))
      (dispatch-click-result! s (and k (replace-kind-click k) ((replace-kind-click k) sp (seg-from sg) (seg-to sg) s this))))
    ;; F0b: what is in the gutter at (x, y): (values spec pos), the gutter kind's spec drawn there and
    ;; the position of its line decoration's line start, or (values #f #f).
    (define/public (gutter-at x y)
      (define-values (r r-y) (row-at-y y))
      (define rx (- (+ x left) x-inset))
      (define by (and r (+ r-y (row-above r))))
      (define sp (and r decorated? (> gutter-w 0)
                      (<= (- (+ gutter-w margin-gap)) rx (- margin-gap))
                      (<= by (- (+ y top-px) pad-y) (+ by (row-text-h r)))
                      (for/first ([sp (in-list (row-lines r))] #:when (gutter-kind-of sp)) sp)))
      (if sp (values sp (row-start r)) (values #f #f)))
    ;; A click in the gutter: the kind's click result, dispatched. #t if it took the click.
    (define/public (click-gutter! sp pos)
      (define k (gutter-kind-of sp))
      (define s (shared-doc-state doc))
      (dispatch-click-result! s (and k (gutter-kind-click k) ((gutter-kind-click k) sp pos s this))))
    ;; A Command-click at p: the ranges' actions there, innermost first, then (in a decorated view)
    ;; the handlers added, until one takes it. #t if one did.
    (define/public (command-click! p)
      (for/or ([f (in-list (append (region-actions (shared-doc-state doc) p 'command-click)
                                   (if decorated? command-click-handlers '())))])
        (and (call-handler "Command-click" f this p) #t)))
    ;; A plain click at p on ranges whose style takes clicks: their actions, innermost first, until one
    ;; takes it. #t if one did (the caret then stays).
    (define/public (region-click! p)
      (for/or ([f (in-list (region-actions (shared-doc-state doc) p 'click))])
        (and (call-handler "click" f this p) #t)))
    ;; A click result (view-kinds.rkt) made on state s, dispatched: #t if it was one.
    (define (dispatch-click-result! s result)
      (define tr (click-result->transaction s result (main-range)))
      (and tr (doc-dispatch! doc tr) #t))
    (define (select-unit! p unit anchor)
      (define t (editor-state-text (shared-doc-state doc)))
      (define L (current-layout))
      (case unit
        [(word)
         (define-values (a1 a2) (word-around t anchor))
         (define-values (p1 p2) (word-around t p))
         (if (< p anchor) (set-selection! a2 p1) (set-selection! a1 p2))]
        [(line)
         (define (ls q) (row-start (row-containing L q rows-cache)))
         (define (le q) (let ([r (row-containing L q rows-cache)]) (or (row-next r) (text-len))))
         (if (< p anchor) (set-selection! (le anchor) (ls p)) (set-selection! (ls anchor) (le p)))]
        [else (set-selection! anchor p)]))
    ;; A right-click at pos: the word there is selected, unless pos is in the selection (so Cut and
    ;; Copy act on all of it), as buffer.rkt's context-click-at! does on text%. For tests.
    (define/public (context-click-at! pos)
      (define-values (sf st) (get-selection))
      (unless (and (< sf st) (<= sf pos st))
        (define t (editor-state-text (shared-doc-state doc)))
        (define len (text-length t))
        (define in-word? (or (and (< pos len) (word-char? (text-char-ref t pos)))
                             (and (> pos 0) (word-char? (text-char-ref t (sub1 pos))))))
        (cond
          [in-word?
           (define p (if (and (< pos len) (word-char? (text-char-ref t pos))) pos (sub1 pos)))
           (define-values (a b) (word-around t p))
           (set-selection! a b)]
          [else (set-caret! pos)])))
    (define/override (on-event e)
      (define-values (w h) (get-client-size))
      (case (and (send e button-down?) (not (activate-for-input!)) 'refused)
        [(refused) (void)]
        [else (on-event* e w h)]))
    (define (on-event* e w h)
      (case (and (context-click-event? e) 'context-click)
        [(context-click)
         (send this focus)
         (context-click-at! (position-at (send e get-x) (send e get-y)))
         (damage!)
         (refresh)
         ;; The menu pops up after this event is handled, not inside it: popped up from inside the
         ;; right-click's own on-event, macOS tracked the menu but never showed it (found live,
         ;; 2026-12-13; a queued popup showed).
         (define handler (view-context-handler))
         (define-values (x y) (values (send e get-x) (send e get-y)))
         (when handler (call-soon (lambda () (handler this x y))))]
        [else (on-mouse-event e w h)]))
    (define (on-mouse-event e w h)
      (case (send e get-event-type)
        [(left-down)
         (end-composition!)
         (send this focus)
         (define now (current-inexact-milliseconds))
         (define xy (cons (send e get-x) (send e get-y)))
         ;; a second click soon after, at the same place (within a few pixels), counts on
         (define near? (and (<= (abs (- (car xy) (car last-click-xy))) 4) (<= (abs (- (cdr xy) (cdr last-click-xy))) 4)))
         (set! clicks (if (and near? (< (- now last-click-time) 400)) (add1 (modulo clicks 3)) 1))
         (set! last-click-time now)
         (set! last-click-xy xy)
         (define-values (p hit) (hit-at (send e get-x) (send e get-y)))
         (define-values (gsp gpos) (gutter-at (send e get-x) (send e get-y)))
         (set! drag-unit (case clicks [(2) 'word] [(3) 'line] [else 'char]))
         (cond
           [(and gsp (not (send e get-shift-down)) (click-gutter! gsp gpos))
            (set! drag-anchor #f)]
           [(and hit (not (send e get-shift-down)) (click-replace! hit))
            (set! drag-anchor #f)]
           [(and (command-down? e) (command-click! p))
            (set! drag-anchor #f)]
           [(and (not (send e get-shift-down)) (region-click! p))
            (set! drag-anchor #f)]
           [(and (send e get-shift-down) (eq? drag-unit 'char))
            (set! drag-anchor (sel-range-anchor (main-range)))
            (set-selection! drag-anchor p)]
           [else
            (set! drag-anchor p)
            (if (eq? drag-unit 'char) (set-caret! p) (select-unit! p drag-unit p))])
         (show-caret!)
         (refresh)]
        [(motion)
         (when (and drag-anchor (send e get-left-down))
           (define y (send e get-y))
           (cond [(< y 0) (scroll-by! (- (line-h)))]
                 [(> y h) (scroll-by! (line-h))])
           (select-unit! (position-at (send e get-x) (max 0 (min (sub1 h) y))) drag-unit drag-anchor)
           (damage!)
           (refresh))
         (unless (and drag-anchor (send e get-left-down))
           (hover! (cons (send e get-x) (send e get-y)) (event-mods e)))]
        [(left-up) (set! drag-anchor #f)]
        [(enter) (hover! (cons (send e get-x) (send e get-y)) (event-mods e))]
        [(leave) (hover! #f '())]
        [else (void)]))))

(define (exact-ceiling* x) (inexact->exact (ceiling x)))
(define (exact-round* x) (inexact->exact (round x)))
(define (exact-floor* x) (inexact->exact (floor x)))
