#lang racket/base
;; The generic renderer for panel descriptions (rackmac/panel.rkt; docs/TEXT-FIRST-SURFACES-DESIGN.md
;; §6). A panel-view% draws one description with native controls, for the paper-colored places
;; (the right-hand slot today; dialogs later), where native controls look right:
;;
;;   a title, the rows (a list-box%: one column for a list view, headed columns for a table or a
;;   tree, a tree's children indented under their parent), the selected row's detail (a read-only
;;   multi-line field), a note line, and one button per action, enabled for the selected row and
;;   hidden when the action's #:shown? says the document's format cannot store it.
;;
;; On the dark bench (#:surface 'bench, the Library sidebar's place) the rows are painted by
;; rackmac/ui/bench-table.rkt instead, since a native list-box% draws the OS's light table there.
;; Both row widgets have the same methods. list-box% is cell-based on macOS (an NSTableView fed by
;; a data source), so neither builds a native view per row: hundreds of rows are cheap in both.
;;
;; The rows are a `list-projection<%>` (rackmac/projection.rkt), so Copy, Select All, Find and Open
;; as Document can reach them without any code in the panel's owner. The view asks for its rows
;; again after each hook its description names, and removes those hooks when it is disposed, so a
;; panel that unloads with its extension leaves nothing behind.
(require racket/class racket/gui/base racket/list racket/string
         "../panel.rkt" "../hook.rkt" "../projection.rkt" "../patch.rkt" "../text-first.rkt"
         "bench-table.rkt" (only-in "tokens.rkt" token))

;; A document view reads an open tab before the file, as the settings file does.
(document-text-reader text-first-read)
(provide panel-view% panel-list%)

;; ---- the rows -------------------------------------------------------------------------------

(define later-column-width 110)
(define scroller-allowance 24)

(define panel-list%
  (class* list-box% (list-projection<%>)
    (init parent)
    (init-field view title [on-change void] [on-default void])
    (define entries (vector))     ; (cons depth row) in display order; empty when no rows
    (define ncols (length (view-columns view)))
    (define keep? (let ([fs (view-filter-list view)]) (if (pair? fs) (cdr (car fs)) (lambda (r) #t))))
    (define/public (set-filter! pred) (set! keep? pred))

    (super-new [parent parent] [label #f] [choices '()]
               [columns (if (eq? (view-kind view) 'list) (list title) (view-columns view))]
               [style (if (eq? (view-kind view) 'list) '(extended) '(extended column-headers))]
               [callback (lambda (lb e)
                           (case (send e get-event-type)
                             [(list-box-dclick) (on-default)]
                             [else (on-change)]))])
    (inherit set get-selections select set-first-visible-item get-number set-column-width)
    (define/override (on-focus on?) (when on? (note-projection-focus! this)) (super on-focus on?))

    ;; Columns after the first are narrow (an author, a date, a state); the first, the row's text, takes
    ;; what they leave, as Finder's Name column does (the Comments panel truncated its comments while
    ;; "By" took the width).
    (define/public (fit-columns! w)
      (when (> ncols 1)
        (define others (* later-column-width (sub1 ncols)))
        (set-column-width 0 (max 80 (- w others scroller-allowance)) 60 10000)
        (for ([k (in-range 1 ncols)]) (set-column-width k later-column-width 40 400))))
    (define/override (on-size w h) (super on-size w h) (fit-columns! w))

    ;; Asks the view for its rows and shows them, keeping the selection on the same keys.
    (define/public (reload!)
      (define kept (map (lambda (d+r) (row-key (cdr d+r))) (selected-entries)))
      (set! entries (list->vector (flatten-rows (filter keep? ((view-rows view))))))
      (cond
        [(zero? (vector-length entries))
         (send/apply this set (list (view-empty view)) (build-list (sub1 ncols) (lambda (_) (list ""))))]
        [else
         (define (cells d+r)
           (define cs (row-cells (cdr d+r)))
           (for/list ([k (in-range ncols)])
             (define c (if (< k (length cs)) (list-ref cs k) ""))
             (if (= k 0) (string-append (make-string (* 4 (car d+r)) #\space) c) c)))
         (define rows (for/list ([d+r (in-vector entries)]) (cells d+r)))
         (send/apply this set (for/list ([k (in-range ncols)]) (map (lambda (r) (list-ref r k)) rows)))
         (for ([d+r (in-vector entries)] [i (in-naturals)]
               #:when (member (row-key (cdr d+r)) kept))
           (select i #t))]))

    (define (selected-entries)
      (for/list ([i (in-list (get-selections))] #:when (< i (vector-length entries))) (vector-ref entries i)))

    ;; The first selected row, or #f.
    (define/public (selected-row)
      (define es (selected-entries))
      (and (pair? es) (cdr (car es))))

    (define/public (row-count) (vector-length entries))
    (define/public (rows) (for/list ([d+r (in-vector entries)]) (cdr d+r)))

    ;; Selects the row with `key` alone (programmatically: no on-change), or clears the
    ;; selection for #f or a key that is not shown. #t when a row was selected.
    (define/public (select-key! key)
      (clear-selection!)
      (define i (and key (for/first ([d+r (in-vector entries)] [i (in-naturals)]
                                     #:when (equal? (row-key (cdr d+r)) key))
                           i)))
      (when i (select i #t) (set-first-visible-item (max 0 (- i 3))))
      (and i #t))

    (define (clear-selection!)
      (for ([i (in-list (get-selections))]) (select i #f)))

    (define (line d+r) (row-line (cdr d+r) (car d+r)))

    ;; ---- text-projection<%> and list-projection<%> ----
    (define/public (projection-title) title)
    (define/public (projection-text) (string-join (for/list ([d+r (in-vector entries)]) (line d+r)) "\n"))
    (define/public (projection-selected-text)
      (define es (selected-entries))
      (and (pair? es) (string-join (map line es) "\n")))
    (define/public (projection-select-all!)
      (unless (zero? (vector-length entries))
        (for ([i (in-range (vector-length entries))]) (select i #t))
        (on-change)))
    (define/public (projection-find! query [dir 'forward])
      (define n (vector-length entries))
      (define q (string-foldcase query))
      (define start (let ([sel (get-selections)]) (if (pair? sel) (car sel) (if (eq? dir 'forward) -1 n))))
      (define hit
        (and (> n 0) (not (string=? q ""))
             (for/first ([k (in-range 1 (add1 n))]
                         #:when (let ([i (modulo (if (eq? dir 'forward) (+ start k) (- start k)) n)])
                                  (string-contains? (string-foldcase (line (vector-ref entries i))) q)))
               (modulo (if (eq? dir 'forward) (+ start k) (- start k)) n))))
      (cond [hit (clear-selection!) (select hit #t) (set-first-visible-item (max 0 (- hit 3))) (on-change) #t]
            [else #f]))))

;; ---- the panel ------------------------------------------------------------------------------

(define (chunk xs n)
  (if (<= (length xs) n) (if (null? xs) '() (list xs)) (cons (take xs n) (chunk (drop xs n) n))))

(define title-font
  (make-font #:size (send normal-control-font get-size) #:family 'system #:weight 'semibold))

(define panel-view%
  (class vertical-panel%
    (init-field panel [surface 'paper])    ; 'paper (native rows) or 'bench (painted rows)
    (super-new [spacing 6] [border 8] [alignment '(left top)])
    (define v (panel-view panel))
    (define actions (panel-actions panel))

    (define header (new message% [parent this] [label (panel-title panel)] [font title-font]
                        [stretchable-width #t]))
    (define filters (view-filter-list v))
    (define dynamic-filters? (procedure? (view-filters v)))   ; asked again on each refresh
    (define filter-choice
      (and (or (pair? filters) dynamic-filters?)
           (new choice% [parent this] [label #f] [choices (map car filters)] [stretchable-width #t]
                [callback (lambda (c e) (choose-filter! (send c get-selection)))])))
    (define form? (eq? (view-kind v) 'form))
    (define lst (and (not form?)
                     (new (if (eq? surface 'bench) bench-table% panel-list%)
                          [parent this] [view v] [title (panel-title panel)]
                          [on-change (lambda () (selection-changed!))]
                          [on-default (lambda () (run-default!))])))
    ;; A form's controls, native: a check box, a choice, or a field applied on Return.
    (define (shown-value x) (if (string? x) x (format "~a" x)))
    (define form-controls
      (for/list ([f (in-list (view-fields v))])
        (define set (field-set! f))
        (define ctl
          (case (field-kind f)
            [(check) (new check-box% [parent this] [label (field-label f)] [value (and ((field-get f)) #t)]
                          [callback (lambda (c e) (set (send c get-value)) (refresh!))])]
            [(choice)
             (define vals (map car (field-choices f)))
             (new choice% [parent this] [label (field-label f)] [choices (map cdr (field-choices f))]
                  [selection (or (index-of vals ((field-get f))) 0)]
                  [callback (lambda (c e) (set (list-ref vals (send c get-selection))) (refresh!))])]
            [else
             (new text-field% [parent this] [label (field-label f)] [init-value (shown-value ((field-get f)))]
                  [callback (lambda (t e)
                              (when (eq? (send e get-event-type) 'text-field-enter)
                                (define raw (send t get-value))
                                (define val (if (eq? (field-kind f) 'number) (string->number raw) raw))
                                (when val (set val))
                                (refresh!)))])]))
        (cons f ctl)))
    (define/public (control-for key)
      (for/first ([f+c (in-list form-controls)] #:when (equal? (field-key (car f+c)) key)) (cdr f+c)))
    (define detail
      (and (view-detail v)
           (new text-field% [parent this] [label #f] [style '(multiple)] [min-height 96]
                [stretchable-height #f])))
    (when detail (send (send detail get-editor) lock #t))
    ;; The detail box's colours, from the theme: racket/gui's multi-line field keeps the colours of the
    ;; appearance it was made in, so after View > Editor Theme it stayed white in Dark (seen in the app).
    (define (restyle-detail!)
      (when detail
        (define bench? (eq? surface 'bench))
        (send detail set-field-background (token (if bench? 'bench 'surface)))
        (define standard (send (send (send detail get-editor) get-style-list) find-named-style "Standard"))
        (when standard
          (define d (new style-delta%))
          (send d set-delta-foreground (token (if bench? 'bench-text 'text)))
          (send standard set-delta d))))
    (restyle-detail!)
    (define/public (detail-colors)          ; (values background foreground) as "#RRGGBB", for tests
      (values (color->hex* (send detail get-field-background))
              (color->hex* (send (send (send (send detail get-editor) get-style-list) find-named-style "Standard") get-foreground))))
    (define note
      (and (view-note v)
           (new message% [parent this] [label ""] [stretchable-width #t] [auto-resize #f])))
    ;; Rows of at most three buttons: a 320 px slot holds three short labels side by side.
    (define buttons
      (append*
       (for/list ([group (in-list (chunk actions 3))])
         (define row-panel (new horizontal-panel% [parent this] [stretchable-height #f]
                                [alignment '(left center)] [spacing 6]))
         (for/list ([a (in-list group)])
           (cons a (new button% [parent row-panel] [label (panel-action-label a)]
                        [callback (lambda (b e) (run-action! a))]))))))

    ;; ---- hooks ----
    (define hooked
      (cons (let ([h (lambda args (restyle-detail!))]) (add-hook! 'theme-changed h) (cons 'theme-changed h))
            (for/list ([name (in-list (view-refresh-on v))])
              (define h (lambda args (refresh!)))
              (add-hook! name h)
              (cons name h))))
    (define disposed? #f)
    (define/public (dispose!)
      (set! disposed? #t)
      (for ([n+h (in-list hooked)]) (remove-hook! (car n+h) (cdr n+h))))
    (define/public (is-disposed?) disposed?)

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
        (send filter-choice clear)
        (for ([f (in-list new)]) (send filter-choice append (car f))))
      (set! filters new)
      (define i (or (and chosen (index-of (map car new) chosen)) 0))
      (when (pair? new)
        (send filter-choice set-selection i)
        (when lst (send lst set-filter! (cdr (list-ref new i))))))
    (define/public (get-panel) panel)
    (define/public (selected-row) (and lst (send lst selected-row)))
    (define/public (detail-text) (and detail (send detail get-value)))
    (define/public (note-text) (and note (send note get-label)))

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
        (define e (send detail get-editor))
        (send e lock #f)
        (send detail set-value (if r ((view-detail v) r) ""))
        (send e lock #t))
      (when note
        (define s ((view-note v)))
        (send note set-label (or s "")))
      (for ([a+b (in-list buttons)])
        (define b (cdr a+b))
        (define shown? (and ((panel-action-shown? (car a+b))) #t))
        (unless (eq? shown? (send b is-shown?)) (send b show shown?))
        (send b enable (and ((panel-action-enabled? (car a+b)) r) #t))))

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
        [else (super on-subwindow-char receiver e)]))

    (refresh!)))

(define (color->hex* c)
  (apply string-append "#" (for/list ([v (list (send c red) (send c green) (send c blue))])
                             (string-upcase (let ([h (number->string v 16)]) (if (= 1 (string-length h)) (string-append "0" h) h))))))
