#lang racket/base
;; The generic renderer for panel descriptions (rackmac/panel.rkt; docs/TEXT-FIRST-SURFACES-DESIGN.md
;; §6). A panel-view% draws one description with Rackmac's own controls (rackmac/ui/controls/;
;; docs/TEXT-ENGINE-DESIGN.md §8, "The chrome", step 5), in the right-hand slot, a dialog, or a
;; document provider's tab:
;;
;;   a title, the rows (a table-control%: one column for a list view, headed columns for a table
;;   or a tree, a tree's children indented under their parent), the selected row's detail (a
;;   read-only text block), a note line, and one button per action, enabled for the selected row
;;   and hidden when the action's #:shown? says the document's format cannot store it.
;;
;; On the bench (#:surface 'bench, the Library sidebar's place) the rows are painted by
;; rackmac/ui/bench-table.rkt instead, in the bench's colors. Both row widgets have the same methods.
;; No native control is left in a panel: every part is a canvas drawing through ui/gfx.rkt.
;;
;; Command keys. Rackmac's menus carry no shortcuts (frame.rkt's header): a Command key reaches a
;; command only through the document's keymap, which the editor canvas asks from its on-char. So a
;; Command key a panel's control does not use itself (Command-S, Command-W, Command-C on the rows...)
;; goes to the current document's keymap, as the find field and the Library sidebar send theirs
;; (#549: the native list took Command-S and nothing saved). Only Command with a character is
;; sent; Command with an arrow, Home, End or Delete stays in the control.
;;
;; The rows are a `list-projection<%>` (rackmac/projection.rkt), so Copy, Select All, Find and Open
;; as Document can reach them without any code in the panel's owner. The view asks for its rows
;; again after each hook its description names, and removes those hooks when it is disposed, so a
;; panel that unloads with its extension leaves nothing behind.
(require racket/class racket/gui/base racket/list racket/string
         "../panel.rkt" "../hook.rkt" "../projection.rkt" "../patch.rkt" "../text-first.rkt"
         (only-in "../editor.rkt" current-buffer)
         (only-in "../input.rkt" dispatch-key-event)
         "bench-table.rkt" (only-in "tokens.rkt" token)
         "controls/main.rkt" "controls/table.rkt" "controls/text-block.rkt")

;; A document view reads an open tab before the file, as the settings file does.
(document-text-reader text-first-read)
(provide panel-view% panel-list% panel-command-key!)

;; ---- Command keys ---------------------------------------------------------------------------

;; Sends e to the current document's keymap when it is Command with a character. #t when a
;; command ran (or a prefix was taken).
(define (panel-command-key! e)
  (define code (send e get-key-code))
  (and (send e get-meta-down) (char? code)
       (let ([b (current-buffer)]) (and b (dispatch-key-event b e) #t))))

;; Whether w's Command keys may go to the document: not from a dialog, which is modal, so a
;; Command-W or Command-O there must not act on the window behind it.
(define (sends-command-keys? w) (not (is-a? (send w get-top-level-window) dialog%)))

;; A control whose unused Command keys go to the document's keymap, after its own keys.
(define (command-keys-mixin %)
  (class %
    (super-new)
    (define/override (handle-key e)
      (or (super handle-key e) (and (sends-command-keys? this) (panel-command-key! e))))))

;; ---- the rows -------------------------------------------------------------------------------

(define later-column-width 110)

(define panel-list%
  (class* (command-keys-mixin table-control%) (list-projection<%>)
    (init-field view title [on-change void] [on-default void])
    (define ncols (length (view-columns view)))
    (define entries (vector))     ; (cons depth row) in display order; empty when no rows
    (define keep? (let ([fs (view-filter-list view)]) (if (pair? fs) (cdr (car fs)) (lambda (r) #t))))
    (define/public (set-filter! pred) (set! keep? pred))

    ;; Columns after the first are narrow (an author, a date, a state); the first, the row's text, takes
    ;; what they leave, as Finder's Name column does (the Comments panel truncated its comments while
    ;; "By" took the width).
    (super-new [columns (if (eq? (view-kind view) 'list) #f (view-columns view))]
               [ncols ncols]
               [fixed (build-list (max 0 (sub1 ncols)) (lambda (_) later-column-width))]
               [empty (view-empty view)]
               [callback (lambda (c e)
                           (case (send e get-event-type)
                             [(list-box-dclick) (on-default)]
                             [else (on-change)]))])
    (inherit set-entries! get-selection set-selection select-all! all-selected?)
    (define/override (on-focus on?) (when on? (note-projection-focus! this)) (super on-focus on?))

    (define (cells d+r)
      (define cs (row-cells (cdr d+r)))
      (for/list ([k (in-range ncols)]) (if (< k (length cs)) (list-ref cs k) "")))

    ;; Asks the view for its rows and shows them, keeping the selection on the same key.
    (define/public (reload!)
      (define kept (let ([r (selected-row)]) (and r (row-key r))))
      (set! entries (list->vector (flatten-rows (filter keep? ((view-rows view))))))
      (set-entries! (for/list ([d+r (in-vector entries)]) (cons (car d+r) (cells d+r))))
      (when kept (select-index! (index-of-key kept))))

    (define (index-of-key key)
      (for/first ([d+r (in-vector entries)] [i (in-naturals)] #:when (equal? (row-key (cdr d+r)) key)) i))
    (define (select-index! i) (set-selection i))

    (define (selected-entries)
      (cond [(all-selected?) (vector->list entries)]
            [(get-selection) => (lambda (i) (if (< i (vector-length entries)) (list (vector-ref entries i)) '()))]
            [else '()]))

    ;; The first selected row, or #f.
    (define/public (selected-row)
      (define es (selected-entries))
      (and (pair? es) (cdr (car es))))

    (define/public (row-count) (vector-length entries))
    (define/public (rows) (for/list ([d+r (in-vector entries)]) (cdr d+r)))
    ;; The cells row i shows, its first indented by its depth (tests read what is drawn).
    (define/public (row-cells-at i) (cells (vector-ref entries i)))
    (define/public (row-depth-at i) (car (vector-ref entries i)))

    ;; Selects the row with `key` alone (programmatically: no on-change), or clears the
    ;; selection for #f or a key that is not shown. #t when a row was selected.
    (define/public (select-key! key)
      (define i (and key (index-of-key key)))
      (select-index! i)
      (and i #t))

    ;; What a click on row i does (tests: a hidden canvas gets no real mouse).
    (define/public (click-row! i)
      (unless (eqv? i (get-selection)) (set-selection i) (on-change)))

    (define (line d+r) (row-line (cdr d+r) (car d+r)))

    ;; ---- text-projection<%> and list-projection<%> ----
    (define/public (projection-title) title)
    (define/public (projection-text) (string-join (for/list ([d+r (in-vector entries)]) (line d+r)) "\n"))
    (define/public (projection-selected-text)
      (define es (selected-entries))
      (and (pair? es) (string-join (map line es) "\n")))
    (define/public (projection-select-all!)
      (unless (zero? (vector-length entries))
        (select-all!)
        (on-change)))
    (define/public (projection-find! query [dir 'forward])
      (define n (vector-length entries))
      (define q (string-foldcase query))
      (define start (or (and (not (all-selected?)) (get-selection)) (if (eq? dir 'forward) -1 n)))
      (define hit
        (and (> n 0) (not (string=? q ""))
             (for/first ([k (in-range 1 (add1 n))]
                         #:when (let ([i (modulo (if (eq? dir 'forward) (+ start k) (- start k)) n)])
                                  (string-contains? (string-foldcase (line (vector-ref entries i))) q)))
               (modulo (if (eq? dir 'forward) (+ start k) (- start k)) n))))
      (cond [hit (set-selection hit) (on-change) #t]
            [else #f]))))

;; ---- the panel ------------------------------------------------------------------------------

(define (chunk xs n)
  (if (<= (length xs) n) (if (null? xs) '() (list xs)) (cons (take xs n) (chunk (drop xs n) n))))

(define panel-view%
  (class vertical-panel%
    (init-field panel [surface 'paper])    ; 'paper (table-control% rows) or 'bench (bench-table% rows)
    (super-new [spacing 4] [border 5] [alignment '(left top)])
    (define v (panel-view panel))
    (define actions (panel-actions panel))
    (define bench? (eq? surface 'bench))
    (define (role paper bench) (if bench? bench paper))

    (define header (new (command-keys-mixin bar-label-control%) [parent this] [label (panel-title panel)]
                        [font control-bold-font] [role (role 'text 'bench-heading)] [stretchable-width #t]))
    (define filters (view-filter-list v))
    (define dynamic-filters? (procedure? (view-filters v)))   ; asked again on each refresh
    (define filter-choice
      (and (or (pair? filters) dynamic-filters?)
           (new (command-keys-mixin chooser-control%) [parent this] [choices (map car filters)]
                [callback (lambda (c e) (choose-filter! (send c get-selection)))])))
    (define form? (eq? (view-kind v) 'form))
    (define lst (and (not form?)
                     (new (if bench? bench-table% panel-list%)
                          [parent this] [view v] [title (panel-title panel)]
                          [on-change (lambda () (selection-changed!))]
                          [on-default (lambda () (run-default!))])))
    ;; A form's controls: a checkbox, a pop-up chooser, or a field applied on Return.
    (define (shown-value x) (if (string? x) x (format "~a" x)))
    (define form-controls
      (for/list ([f (in-list (view-fields v))])
        (define set (field-set! f))
        (define ctl
          (case (field-kind f)
            [(check) (new (command-keys-mixin checkbox-control%) [parent this] [label (field-label f)]
                          [value (and ((field-get f)) #t)]
                          [callback (lambda (c e) (set (send c get-value)) (refresh!))])]
            [(choice)
             (define vals (map car (field-choices f)))
             (new (command-keys-mixin chooser-control%) [parent this] [label (field-label f)]
                  [choices (map cdr (field-choices f))]
                  [selection (or (index-of vals ((field-get f))) 0)]
                  [callback (lambda (c e) (set (list-ref vals (send c get-selection))) (refresh!))])]
            [else
             (new (command-keys-mixin text-field-control%) [parent this] [label (field-label f)]
                  [init-value (shown-value ((field-get f)))]
                  [callback (lambda (t e)
                              (when (eq? (send e get-event-type) 'text-field-enter)
                                (define raw (send t get-value))
                                (define val (if (eq? (field-kind f) 'number) (string->number raw) raw))
                                (when val (set val))
                                (refresh!)))])]))
        (cons f ctl)))
    (define/public (control-for key)
      (for/first ([f+c (in-list form-controls)] #:when (equal? (field-key (car f+c)) key)) (cdr f+c)))
    ;; The detail: its colors are read from the theme when it is drawn, so View > Editor Theme
    ;; reaches it (the native multi-line field kept the colors of the appearance it was made in).
    (define detail-roles (if bench? '(bench bench-rule bench-text) '(surface stroke text)))
    (define detail
      (and (view-detail v)
           (new text-block-control% [parent this] [min-height 96] [roles detail-roles])))
    (define/public (detail-colors)          ; (values background foreground) as "#RRGGBB", for tests
      (values (color->hex* (token (car detail-roles))) (color->hex* (token (caddr detail-roles)))))
    (define note
      (and (view-note v)
           (new bar-label-control% [parent this] [label ""] [role (role 'text-2 'bench-text)]
                [stretchable-width #t])))
    ;; Rows of at most three buttons: a 320 px slot holds three short labels side by side. They take
    ;; no focus, as the find row's do: clicked, and the keyboard stays in the rows.
    (define buttons
      (append*
       (for/list ([group (in-list (chunk actions 3))])
         (define row-panel (new horizontal-panel% [parent this] [stretchable-height #f]
                                [alignment '(left center)] [spacing 0]))
         (for/list ([a (in-list group)])
           (cons a (new button-control% [parent row-panel] [label (panel-action-label a)] [takes-focus? #f]
                        [callback (lambda (b e) (run-action! a))]))))))

    ;; The controls of the panel, in order (tests: no native control is left).
    (define/public (panel-controls)
      (let walk ([w this])
        (if (is-a? w area-container<%>) (append-map walk (send w get-children)) (list w))))

    ;; ---- hooks ----
    (define hooked
      (cons (let ([h (lambda args (restyle!))]) (add-hook! 'theme-changed h) (cons 'theme-changed h))
            (for/list ([name (in-list (view-refresh-on v))])
              (define h (lambda args (refresh!)))
              (add-hook! name h)
              (cons name h))))
    ;; Controls repaint themselves on a change of theme (control.rkt); the bench's rows are a plain
    ;; canvas that sets its own ground.
    (define (restyle!) (when (and lst bench?) (send lst refresh-colors!)))
    (define disposed? #f)
    (define/public (dispose!)
      (set! disposed? #t)
      (for ([n+h (in-list hooked)]) (remove-hook! (car n+h) (cdr n+h))))
    (define/public (is-disposed?) disposed?)

    ;; The keyboard goes to the rows, or a form's first control (a document provider's tab gives
    ;; its view the focus: basic-document.rkt's take-focus!), never to the panel itself.
    (define/override (focus)
      (define target (or lst (and (pair? form-controls) (cdr (car form-controls)))))
      (if target (send target focus) (super focus)))

    ;; ---- state ----
    (define/public (get-list) lst)
    ;; Shows only the rows the i-th filter keeps (the choice above the list does this).
    (define/public (choose-filter! i)
      (when (and filter-choice lst)
        (send filter-choice set-selection i)
        (send lst set-filter! (cdr (list-ref filters i)))
        (refresh!)))
    (define/public (filter-label) (and filter-choice (send filter-choice get-string-selection)))
    (define/public (filter-labels) (map car filters))
    ;; Filters that depend on what is shown: the choice is rebuilt when their labels change, keeping the
    ;; chosen label when it is still offered (else the first), and the list takes the new predicate.
    (define (refresh-filters!)
      (define chosen (and filter-choice (send filter-choice get-string-selection)))
      (define new (view-filter-list v))
      (unless (equal? (map car new) (map car filters))
        (send filter-choice set-choices! (map car new)))
      (set! filters new)
      (define i (or (and chosen (index-of (map car new) chosen)) 0))
      (when (pair? new)
        (send filter-choice set-selection i)
        (when lst (send lst set-filter! (cdr (list-ref new i))))))
    (define/public (get-panel) panel)
    (define/public (selected-row) (and lst (send lst selected-row)))
    (define/public (detail-text) (and detail (send detail get-value)))
    (define/public (note-text) (and note (send note get-label)))
    (define/public (get-filter-choice) filter-choice)

    (define/public (refresh!)
      (when dynamic-filters? (refresh-filters!))
      (when lst (send lst reload!))
      (for ([f+c (in-list form-controls)])
        (define f (car f+c)) (define c (cdr f+c)) (define now ((field-get f)))
        (case (field-kind f)
          [(check) (send c set-value (and now #t))]
          [(choice) (let ([i (index-of (map car (field-choices f)) now)]) (when i (send c set-selection i)))]
          [else (send c set-value (shown-value now))]))
      (update-chrome!))

    ;; Selects the row with `key` without telling the description (the caller is following
    ;; something else, e.g. the caret, so nothing must move back).
    (define/public (select-key! key)
      (when lst (send lst select-key! key))
      (update-chrome!))

    (define (selection-changed!)
      (update-chrome!)
      (define on-select (view-on-select v))
      (define r (selected-row))
      (when (and on-select r) (on-select r)))

    (define (update-chrome!)
      (define r (selected-row))
      (when detail
        (define s (if r ((view-detail v) r) ""))
        (unless (equal? s (send detail get-value)) (send detail set-value s)))
      (when note
        (define s ((view-note v)))
        (unless (equal? (or s "") (send note get-label)) (send note set-label (or s ""))))
      (for ([a+b (in-list buttons)])
        (define b (cdr a+b))
        (define shown? (and ((panel-action-shown? (car a+b))) #t))
        (unless (eq? shown? (send b is-shown?)) (send b show shown?))
        (define on? (and ((panel-action-enabled? (car a+b)) r) #t))
        (unless (eq? on? (send b is-enabled?)) (send b enable on?))))

    (define/public (action-enabled? label)
      (define a (findf (lambda (a) (equal? (panel-action-label a) label)) actions))
      (and a ((panel-action-enabled? a) (selected-row)) #t))

    ;; Whether the action's button is shown now (#:shown?: the format may not store the action).
    (define/public (action-shown? label)
      (define a+b (findf (lambda (a+b) (equal? (panel-action-label (car a+b)) label)) buttons))
      (and a+b (send (cdr a+b) is-shown?)))

    ;; Runs the action named `label` (tests, and anything that wants a panel's own action).
    (define/public (run-action-named! label)
      (define a (findf (lambda (a) (equal? (panel-action-label a) label)) actions))
      (unless a (raise-argument-error 'run-action-named! "the label of one of the panel's actions" label))
      (run-action! a))

    ;; A document view's rows are read again first, so an action sees the text as it is now (an edit
    ;; in the open tab, a sync); a list of edits it returns is that text's patch, normalized and
    ;; written to the tab or the file (rackmac/text-first.rkt).
    (define (run-action! a)
      (when (and lst (view-path v)) (send lst reload!))
      (define r (selected-row))
      (when (and ((panel-action-shown? a)) ((panel-action-enabled? a) r))
        (define result ((panel-action-proc a) r))
        (when (and (view-path v) (pair? result) (andmap edit? result))
          (define path ((view-path v)))
          (define text (or (text-first-read path) ""))
          (define es (normalize-edits text result))
          (unless (null? es) (text-first-write! path (apply-edits text es) es)))
        (refresh!)))

    (define (run-default!)
      (define a (findf panel-action-default? actions))
      (when a (run-action! a)))

    (define/override (on-subwindow-char receiver e)
      (cond
        [(and (eq? receiver lst) (memv (send e get-key-code) '(#\return #\newline numpad-enter)))
         (run-default!)
         #t]
        ;; The bench's rows use no Command key themselves (bench-table.rkt), so theirs go to the
        ;; document's keymap here; every other control sends its own, after its own keys.
        [(and bench? (eq? receiver lst) (sends-command-keys? this) (panel-command-key! e)) #t]
        [else (super on-subwindow-char receiver e)]))

    (refresh!)))

(define (color->hex* c)
  (apply string-append "#" (for/list ([v (list (send c red) (send c green) (send c blue))])
                             (string-upcase (let ([h (number->string v 16)]) (if (= 1 (string-length h)) (string-append "0" h) h))))))
