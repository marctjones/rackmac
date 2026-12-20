#lang racket/base
;; The grid of a table document (docs/TABULAR-MODE-DESIGN.md §4, §5.1-5.3, tab-grid): a view-based
;; NSTableView in an NSScrollView in a panel%, hosted the way docs/spikes/table-grid.rkt (checks B1-B5)
;; and rackmac/docx-view.rkt do. The grid owns nothing: it asks the table-document% for the text of the
;; cells on screen (read from the tab's text and its CSV structure, D5b), and every change goes back to the
;; document, which makes it one edit of that text; the document calls `refresh!` after any change to the
;; text, the grid's own or an Undo. So the native table is swappable and everything but the drawing is
;; tested without it (tests/table-document-test.rkt).
;;
;; What it does: rows and columns named A, B, C like a spreadsheet's, a row-number gutter, header rows in
;; a medium weight, banded rows; a rectangular selection with an active cell (drawn over the table by a
;; subclass, as spike check B4 did, because NSTableView selects rows); the keys of §5.2 that are not
;; menu commands (arrows, ⇧-arrows, ⌘-arrows, Tab, Return, Delete, typing to replace); editing a cell in
;; place (B3); a click on a column letter or a row number selects it.
;;
;; The rules the spikes found, kept here:
;; - Cocoa work runs atomically in an autorelease pool of its own (`cocoa`), and what is kept is retained.
;; - A cell's text field is editable only while it is being edited, so a click reaches the table (B3).
;; - Callbacks from Cocoa do only quick work; anything that edits the document is queued.
;; - Command keys (⌘, ⌃, ⌥) go to Rackmac's keymaps, as the canvas's keys do (B5, docx-view.rkt).
;; - Every selector the code is not sure of is guarded: an unrecognized selector aborts the process.
;; - Closing releases everything natively; the table of views by address is cleared.
;;
;; Not built yet: merged cells (the model has them for Docling tables; B4 sketched overlay views),
;; column widths kept between sessions, the cell bar, drag-reordering of columns (menu commands move
;; them), VoiceOver beyond what NSTableView gives for free.
(require racket/class racket/gui/base racket/list racket/string
         ffi/unsafe ffi/unsafe/atomic
         (only-in ffi/unsafe/objc tell tellv define-objc-class objc_lookUpClass _id _BOOL super-tell self)
         "table-document.rkt" "../../platform.rkt" "../../hook.rkt" "../../command.rkt" "../../keymap.rkt" "../../input.rkt")
(provide table-view% table-view-available? grid-views-freed)

(define table-view-available? (mac?))
(define-syntax-rule (when-mac body ...) (when table-view-available? body ...))

;; ---- Cocoa ---------------------------------------------------------------------------------
(define-cstruct _NSPoint ([x _double] [y _double]))
(define-cstruct _NSSize ([width _double] [height _double]))
(define-cstruct _NSRect ([origin _NSPoint] [size _NSSize]))
(define-cstruct _NSRange ([location _ulong] [length _ulong]))
(define (rect x y w h) (make-NSRect (make-NSPoint x y) (make-NSSize w h)))
(define (rx r) (NSPoint-x (NSRect-origin r)))
(define (ry r) (NSPoint-y (NSRect-origin r)))
(define (rw r) (NSSize-width (NSRect-size r)))
(define (rh r) (NSSize-height (NSRect-size r)))

(define-syntax-rule (cocoa body ...) (call-cocoa (lambda () body ...)))
(define (call-cocoa thunk)
  (start-atomic)
  (define pool (tell (tell (cls "NSAutoreleasePool") alloc) init))
  (dynamic-wind void thunk (lambda () (tellv pool release) (end-atomic))))
(define (cls name) (objc_lookUpClass name))
(define (ns s) (tell (cls "NSString") stringWithUTF8String: #:type _string s))
(define (from-ns o) (and o (tell #:type _string o UTF8String)))
(define (run-now thunk) (thunk))

(define sel_registerName (and table-view-available? (get-ffi-obj "sel_registerName" #f (_fun _string -> _pointer))))
(define sel_getName (and table-view-available? (get-ffi-obj "sel_getName" #f (_fun _pointer -> _string))))
(define fill-rect (and table-view-available? (get-ffi-obj "NSRectFillUsingOperation" #f (_fun _NSRect _ulong -> _void))))

;; NSTextAlignment: Apple silicon uses the iOS values (center 1, right 2), Intel the old AppKit ones (see docx-view.rkt).
(define ios-alignment? (eq? (system-type 'arch) 'aarch64))
;; The grid's metrics, in points.
(define row-height 20.0)
(define default-column-width 120.0)
(define cell-font-size 13.0)

;; ---- the subclasses --------------------------------------------------------------------------
(define grids (make-hash))                ; table view address -> table-view%
(define (grid-of tv) (hash-ref grids (cast tv _pointer _intptr) #f))
(define freed 0)
(define (grid-views-freed) freed)

(define RackmacTableSource #f)
(define RackmacGrid #f)

;; The grid whose table holds this text field.
(define (grid-of-field tf)
  (define tv (let loop ([v tf]) (cond [(not v) #f]
                                      [(tell #:type _BOOL v isKindOfClass: (cls "NSTableView")) v]
                                      [else (loop (tell v superview))])))
  (and tv (grid-of tv)))

(define (eval-objc-classes!)
  (define-objc-class RackmacTableSource* (cls "NSObject")
    []
    (-a #:async-apply run-now _long (numberOfRowsInTableView: [_id tv])
        (define g (grid-of tv))
        (if g (send g row-count) 0))
    (-a #:async-apply run-now _id (tableView: [_id tv] viewForTableColumn: [_id col] row: [_long row])
        (define g (grid-of tv))
        (define tf (or (tell tv makeViewWithIdentifier: (ns "cell") owner: #f) (new-cell-view)))
        (when g (send g fill-cell! tf (from-ns (tell col identifier)) row))
        (tellv tf setDelegate: self)           ; the field, not the table, is sent controlTextDidEndEditing:
        tf)
    ;; a click on a column's letter selects the column
    (-a #:async-apply run-now _void (tableView: [_id tv] didClickTableColumn: [_id col])
        (define g (grid-of tv))
        (when g (send g header-clicked! (from-ns (tell col identifier)))))
    ;; Escape sends cancelOperation: and, per spike check B3, nothing to controlTextDidEndEditing:, so the
    ;; grid hears of it here (the field editor's command), and the answer NO leaves AppKit to cancel.
    (-a #:async-apply run-now _BOOL (control: [_id c] textView: [_id tvw] doCommandBySelector: [_pointer sel])
        (define g (grid-of-field c))
        (when (and g (equal? (sel_getName sel) "cancelOperation:")) (send g edit-cancelled!))
        #f)
    ;; Return, Tab and Backtab (16, 17, 18) and a click away (0) commit; Escape (23) does not.
    (-a #:async-apply run-now _void (controlTextDidEndEditing: [_id note])
        (define tf (tell note object))
        (define g (grid-of-field tf))
        (define movement
          (tell #:type _long (tell (tell note userInfo) objectForKey: (ns "NSTextMovement")) integerValue))
        (when g (send g edit-ended! (from-ns (tell tf stringValue)) movement))))
  (define-objc-class RackmacGrid* (cls "NSTableView")
    []
    (-a #:async-apply run-now _void (dealloc) (set! freed (add1 freed)))
    (-a #:async-apply run-now _void (mouseDown: [_id ev])
        (define g (grid-of self))
        (cond
          ;; decided here, done later: selecting runs hooks and repaints, which must not happen inside the callback
          [g (define at (cell-at self ev))
             (define extend? (shift? ev))
             (define clicks (tell #:type _long ev clickCount))
             (queue-callback (lambda () (send g mouse-down! (and at (car at)) (and at (cdr at)) extend? clicks)))]
          [else (super-tell #:type _void mouseDown: ev)]))
    (-a #:async-apply run-now _void (mouseDragged: [_id ev])
        (define g (grid-of self))
        (define at (and g (cell-at self ev)))
        (when (and at (>= (cdr at) 0)) (queue-callback (lambda () (send g mouse-dragged! (car at) (cdr at))))))
    ;; The grid's own keys, then Rackmac's keymaps; whatever neither takes is dropped (NSTableView's own
    ;; handling would move a row selection that is not drawn).
    (-a #:async-apply run-now _void (keyDown: [_id ev])
        (define g (grid-of self))
        (unless (and g (send g key-down! ev))
          (void)))
    (-a #:async-apply run-now _void (drawRect: [_NSRect r])
        (super-tell #:type _void drawRect: #:type _NSRect r)
        (define g (grid-of self))
        (when g (send g draw-selection! self))))
  (set! RackmacTableSource RackmacTableSource*)
  (set! RackmacGrid RackmacGrid*))

(when-mac (eval-objc-classes!))

(define (new-cell-view)
  (define tf (tell (tell (cls "NSTextField") alloc) initWithFrame: #:type _NSRect (rect 0.0 0.0 default-column-width row-height)))
  (tellv tf setBordered: #:type _BOOL #f)
  (tellv tf setDrawsBackground: #:type _BOOL #f)
  (tellv tf setEditable: #:type _BOOL #f)
  (tellv tf setLineBreakMode: #:type _uint64 4)              ; truncate the tail
  (tellv tf setIdentifier: (ns "cell"))
  (tell tf autorelease))

(define (modifier-bit ev n) (positive? (bitwise-and (tell #:type _uint64 ev modifierFlags) (arithmetic-shift 1 n))))
(define (shift? ev) (modifier-bit ev 17))

;; (cons row model-column) under the event; model-column -1 is the gutter. #f outside the cells.
(define (cell-at tv ev)
  (define p (tell #:type _NSPoint tv convertPoint: #:type _NSPoint (tell #:type _NSPoint ev locationInWindow) fromView: #f))
  (define r (tell #:type _long tv rowAtPoint: #:type _NSPoint p))
  (define c (tell #:type _long tv columnAtPoint: #:type _NSPoint p))
  (and (>= r 0) (>= c 0) (cons r (sub1 c))))

(define (key-code-of ev)
  (define kc (tell #:type _ushort ev keyCode))
  (case kc
    [(123) 'left] [(124) 'right] [(125) 'down] [(126) 'up] [(115) 'home] [(119) 'end]
    [(116) 'prior] [(121) 'next] [(117) 'delete] [(53) 'escape]
    [(36 76) #\return] [(48) #\tab] [(51) #\backspace]
    [else
     (define s (from-ns (tell ev charactersByApplyingModifiers: #:type _ulong 0)))
     (and s (= 1 (string-length s)) (char-downcase (string-ref s 0)))]))

;; A key that types a character: one printable character, and nothing in the private range AppKit uses
;; for arrows and function keys.
(define (printable? s)
  (and s (= 1 (string-length s))
       (let ([n (char->integer (string-ref s 0))])
         (and (>= n 32) (not (= n 127)) (not (<= #xF700 n #xF8FF))))))

;; ---- the view --------------------------------------------------------------------------------

(define table-view%
  (class vertical-panel%
    (init-field document)
    (super-new [spacing 0] [border 0])
    (define host (new host-panel% [parent this] [on-resize void]))
    (define scroll #f) (define tv #f) (define source #f)
    (define editing #f)                  ; #f, or (cons row column) of the cell being edited
    (define column-count 0)              ; model columns the native table has
    (define/public (get-host) host)
    (define/public (get-table-view) tv)
    (define/public (row-count) (send document nrows))
    (define/public (editing-cell) editing)

    (define (build!)
      (cocoa
       (define host-view (send host get-client-handle))
       (define bounds (tell #:type _NSRect host-view bounds))
       (set! scroll (tell (tell (cls "NSScrollView") alloc) initWithFrame: #:type _NSRect bounds))
       (tellv scroll setHasVerticalScroller: #:type _BOOL #t)
       (tellv scroll setHasHorizontalScroller: #:type _BOOL #t)
       (tellv scroll setAutoresizingMask: #:type _uint64 18)
       (set! tv (tell (tell RackmacGrid alloc) initWithFrame: #:type _NSRect bounds))
       (when (tell #:type _BOOL tv respondsToSelector: #:type _pointer (sel_registerName "setStyle:"))
         (tellv tv setStyle: #:type _long 4))                              ; plain: no inset, cells start at the edge
       (tellv tv setRowHeight: #:type _double row-height)
       (tellv tv setIntercellSpacing: #:type _NSSize (make-NSSize 1.0 1.0))
       (tellv tv setGridStyleMask: #:type _uint64 3)                    ; solid grid lines, both ways
       (tellv tv setUsesAlternatingRowBackgroundColors: #:type _BOOL #t)
       (tellv tv setColumnAutoresizingStyle: #:type _uint64 0)          ; none: wide tables scroll sideways
       (tellv tv setAllowsColumnReordering: #:type _BOOL #f)
       (tellv tv setAllowsColumnSelection: #:type _BOOL #f)
       (tellv tv setSelectionHighlightStyle: #:type _long -1)           ; rows are never highlighted: the grid paints cells
       (set! source (tell (tell RackmacTableSource alloc) init))
       (hash-set! grids (cast tv _pointer _intptr) this)
       (tellv tv setDataSource: source)
       (tellv tv setDelegate: source)
       (tellv scroll setDocumentView: tv)
       (tellv tv release)                       ; the scroll view holds it
       (tellv host-view addSubview: scroll)
       (sync-columns!)
       (tellv tv reloadData)))

    ;; One gutter column ("g") and a column per model column, identified by its index.
    (define (add-column! id title width)
      (define col (tell (tell (cls "NSTableColumn") alloc) initWithIdentifier: (ns id)))
      (tellv col setWidth: #:type _double width)
      (tellv col setTitle: (ns title))
      (tellv (tell col headerCell) setTitle: (ns title))
      (tellv tv addTableColumn: col)
      (tellv col release))
    (define (gutter-width) (+ 22.0 (* 8.0 (string-length (number->string (max 1 (send document nrows)))))))
    (define (sync-columns!)
      (define want (send document ncols))
      (define cols (tell tv tableColumns))
      (when (zero? (tell #:type _ulong cols count))
        (add-column! "g" "" (gutter-width)))
      (let loop ()
        (when (> column-count want)
          (define last (tell (tell tv tableColumns) lastObject))
          (tellv tv removeTableColumn: last)
          (set! column-count (sub1 column-count))
          (loop)))
      (let loop ()
        (when (< column-count want)
          (add-column! (number->string column-count) (column-label column-count) default-column-width)
          (set! column-count (add1 column-count))
          (loop)))
      (define g (tell (tell tv tableColumns) objectAtIndex: #:type _ulong 0))
      (tellv g setWidth: #:type _double (gutter-width))
      (for ([i (in-range column-count)])      ; titles follow the position, whatever was added or removed
        (define col (tell (tell tv tableColumns) objectAtIndex: #:type _ulong (add1 i)))
        (tellv (tell col headerCell) setTitle: (ns (column-label i)))))

    ;; ---- the data source asks ----
    (define/public (fill-cell! tf id row)
      (define header? (send document header-row? row))
      (tellv tf setEditable: #:type _BOOL #f)
      (tellv tf setFont: (if header?
                             (tell (cls "NSFont") systemFontOfSize: #:type _double cell-font-size weight: #:type _double 0.3)
                             (tell (cls "NSFont") systemFontOfSize: #:type _double cell-font-size)))
      (cond
        [(equal? id "g")
         (tellv tf setStringValue: (ns (number->string (add1 row))))
         (tellv tf setAlignment: #:type _long (if ios-alignment? 1 2))   ; centred
         (tellv tf setTextColor: (tell (cls "NSColor") secondaryLabelColor))]
        [else
         (define c (string->number id))
         (tellv tf setAlignment: #:type _long 0)
         (tellv tf setTextColor: (tell (cls "NSColor") labelColor))
         (tellv tf setStringValue: (ns (if (< c (send document ncols)) (send document cell-text row c) "")))]))
    (define/public (header-clicked! id)
      (define c (string->number id))
      (queue-callback (lambda () (when c (send document select-columns! c c)))))

    ;; ---- the document changed ----
    (define/public (refresh!)
      (when tv
        (cocoa (sync-columns!) (tellv tv reloadData) (tellv tv setNeedsDisplay: #:type _BOOL #t))))
    (define/public (show-selection!)
      (when tv
        (define-values (r c) (send document active-cell))
        (cocoa (tellv tv scrollRowToVisible: #:type _long r)
               (tellv tv scrollColumnToVisible: #:type _long (add1 c))
               (tellv tv setNeedsDisplay: #:type _BOOL #t))))
    (define/public (focus-grid!)
      (when tv
        (cocoa (define w (tell tv window))
               (when w (tellv w makeFirstResponder: tv)))))

    ;; The selected rectangle over the cells, and a ring on the active cell.
    (define (slot-rect r c)       ; model column c, or -1 for the gutter
      (define rr (tell #:type _NSRect tv rectOfRow: #:type _long r))
      (define cr (tell #:type _NSRect tv rectOfColumn: #:type _long (add1 c)))
      (rect (rx cr) (ry rr) (rw cr) (rh rr)))
    (define (union a b)
      (define x0 (min (rx a) (rx b))) (define y0 (min (ry a) (ry b)))
      (rect x0 y0 (- (max (+ (rx a) (rw a)) (+ (rx b) (rw b))) x0) (- (max (+ (ry a) (rh a)) (+ (ry b) (rh b))) y0)))
    (define draws 0)
    (define/public (draw-count) draws)
    (define/public (draw-selection! view)
      (set! draws (add1 draws))
      (define-values (r0 c0 r1 c1) (send document selection-range))
      (define-values (fr fc) (send document active-cell))
      (define accent (tell (cls "NSColor") controlAccentColor))
      (when (and (< r1 (send document nrows)) (< c1 (send document ncols)))
        (when (> (send document selection-count) 1)
          (tellv (tell accent colorWithAlphaComponent: #:type _double 0.22) setFill)
          (fill-rect (union (slot-rect r0 c0) (slot-rect r1 c1)) 2))
        (tellv accent setStroke)
        (define ring (slot-rect fr fc))
        (define path (tell (cls "NSBezierPath") bezierPathWithRect:
                           #:type _NSRect (rect (+ (rx ring) 1.0) (+ (ry ring) 1.0) (- (rw ring) 2.0) (- (rh ring) 2.0))))
        (tellv path setLineWidth: #:type _double 2.0)
        (tellv path stroke)))

    ;; ---- the mouse ----
    (define/public (mouse-down! r c extend? clicks)
      (when editing (cocoa (tellv (tell tv window) makeFirstResponder: tv)))     ; a click away commits the edit
      (cocoa (define w (tell tv window)) (when w (tellv w makeFirstResponder: tv)))
      (when r
        (cond
          [(< c 0) (send document select-rows! r r)]
          [else (send document select-cell! r c #:extend? extend?)
                (when (and (>= clicks 2) (not extend?)) (begin-edit!))])))
    (define/public (mouse-dragged! r c) (send document select-cell! r c #:extend? #t))

    ;; ---- editing in place ----
    (define/public (editing?) (and editing #t))
    ;; Starts editing the active cell. initial: typed text that replaces the cell's, else its own text is kept
    ;; and selected.
    (define/public (begin-edit! [initial #f])
      (define-values (r c) (send document active-cell))
      (when (and editing (not (native-editing?))) (set! editing #f))     ; a cancel nobody told us of
      (unless (or editing (send document read-only-reason) (not tv))
        (cocoa
         (define view (tell tv viewAtColumn: #:type _long (add1 c) row: #:type _long r makeIfNecessary: #:type _BOOL #t))
         (when view
           (tellv view setEditable: #:type _BOOL #t)
           (when initial (tellv view setStringValue: (ns initial)))
           (set! editing (cons r c))
           (tellv tv editColumn: #:type _long (add1 c) row: #:type _long r withEvent: #f select: #:type _BOOL (not initial))))))
    (define (native-editing?)
      (define cell editing)
      (and cell tv
           (cocoa (define v (tell tv viewAtColumn: #:type _long (add1 (cdr cell)) row: #:type _long (car cell) makeIfNecessary: #:type _BOOL #f))
                  (and v (tell v currentEditor) #t))))
    ;; Escape: the cell keeps its text, and shows it (a typed first character is taken back).
    (define/public (edit-cancelled!)
      (set! editing #f)
      (queue-callback (lambda () (refresh!) (focus-grid!))))
    ;; The field ended editing (from the delegate, or a test). movement: AppKit's NSTextMovement.
    (define/public (edit-ended! text movement)
      (define cell editing)
      (set! editing #f)
      (when (eqv? movement 23) (set! cell #f))
      (queue-callback
       (lambda ()
         (unless cell (refresh!) (focus-grid!))
         (when cell
           (when (and text (memv movement '(16 17 18 0)))
             (send document set-cell-text! (car cell) (cdr cell) text))
           (define r (car cell)) (define c (cdr cell))
           (define nr (send document nrows)) (define nc (send document ncols))
           (case movement
             [(16) (send document select-cell! (min (sub1 nr) (add1 r)) c)]
             [(17) (send document select-cell! r (min (sub1 nc) (add1 c)))]
             [(18) (send document select-cell! r (max 0 (sub1 c)))]
             [else (void)])
           (refresh!)
           (focus-grid!)))))

    ;; ---- the keyboard ----
    (define (go! dr dc extend?)
      (define-values (r c) (send document active-cell))
      (send document select-cell! (max 0 (min (sub1 (send document nrows)) (+ r dr)))
            (max 0 (min (sub1 (send document ncols)) (+ c dc))) #:extend? extend?))
    ;; Handles a key that is the grid's own. code: key-code-of's answer. chars: what it types. -> #t when taken.
    (define/public (handle-key! code chars shift? cmd? ctrl? alt?)
      (define-values (r c) (send document active-cell))
      (define last-r (sub1 (send document nrows))) (define last-c (sub1 (send document ncols)))
      (cond
        [(and cmd? (memq code '(left right up down)))
         (case code
           [(left) (send document select-cell! r 0 #:extend? shift?)]
           [(right) (send document select-cell! r last-c #:extend? shift?)]
           [(up) (send document select-cell! 0 c #:extend? shift?)]
           [(down) (send document select-cell! last-r c #:extend? shift?)])
         #t]
        [(or cmd? ctrl? alt?) #f]                       ; Rackmac's keymaps
        [(eq? code 'left) (go! 0 -1 shift?) #t]
        [(eq? code 'right) (go! 0 1 shift?) #t]
        [(eq? code 'up) (go! -1 0 shift?) #t]
        [(eq? code 'down) (go! 1 0 shift?) #t]
        [(eq? code 'home) (send document select-cell! r 0) #t]
        [(eq? code 'end) (send document select-cell! r last-c) #t]
        [(eq? code 'prior) (go! -20 0 shift?) #t]
        [(eq? code 'next) (go! 20 0 shift?) #t]
        [(eqv? code #\tab) (if shift? (go! 0 -1 #f) (go! 0 1 #f)) #t]
        [(eqv? code #\return) (if shift? (go! -1 0 #f) (begin-edit!)) #t]
        [(memq code '(delete backspace)) (send document clear-selection!) #t]
        [(eqv? code #\backspace) (send document clear-selection!) #t]
        [(eq? code 'escape) #t]
        [(printable? chars) (begin-edit! chars) #t]
        [else #f]))
    ;; Whether the grid takes the key itself (what handle-key! does), decided without touching anything.
    (define/public (grid-key? code chars cmd? ctrl? alt?)
      (cond [(and cmd? (memq code '(left right up down))) #t]
            [(or cmd? ctrl? alt?) #f]
            [(memq code '(left right up down home end prior next delete backspace escape)) #t]
            [(memv code '(#\tab #\return #\backspace)) #t]
            [else (printable? chars)]))
    ;; AppKit's keyDown: calls this inside its callback, so only the decision is made here: the key's effect
    ;; (selecting, editing, running a command) is queued.
    (define/public (key-down! ev)
      (define cmd? (modifier-bit ev 20)) (define ctrl? (modifier-bit ev 18))
      (define alt? (modifier-bit ev 19)) (define shift (modifier-bit ev 17))
      (define code (key-code-of ev))
      (define chars (from-ns (tell ev characters)))
      (cond
        [(grid-key? code chars cmd? ctrl? alt?)
         (queue-callback (lambda () (handle-key! code chars shift cmd? ctrl? alt?)))
         #t]
        [else
         (define k (and code (or cmd? ctrl? alt? (symbol? code))
                        (event->key (new key-event% [key-code code] [shift-down shift] [control-down ctrl?]
                                         [meta-down (if (mac?) cmd? alt?)] [alt-down alt?]))))
         (define tab (send document get-tab))
         (define-values (kind name) (if k (lookup-key (send tab get-keymaps) (list k)) (values #f #f)))
         (cond
           [(eq? kind 'command)
            ;; the tab that got the key runs it, even if the focus moves before the callback (buffer.rkt's
         ;; run-key-command binds the command context to it)
         (queue-callback (lambda () (send tab run-key-command name k)))
            #t]
           [else #f])]))

    ;; ---- for tests ----
    (define/public (native-row-count) (cocoa (tell #:type _long tv numberOfRows)))
    (define/public (native-column-count) (cocoa (tell #:type _long tv numberOfColumns)))
    (define/public (native-column-titles)
      (cocoa (for/list ([i (in-range (tell #:type _long tv numberOfColumns))])
               (from-ns (tell (tell (tell (tell tv tableColumns) objectAtIndex: #:type _ulong i) headerCell) stringValue)))))
    ;; The text the native cell at (row, model column) shows: -1 is the gutter.
    (define/public (native-cell-text r c)
      (cocoa (define v (tell tv viewAtColumn: #:type _long (add1 c) row: #:type _long r makeIfNecessary: #:type _BOOL #t))
             (and v (from-ns (tell v stringValue)))))
    (define/public (native-cell-editable? r c)
      (cocoa (define v (tell tv viewAtColumn: #:type _long (add1 c) row: #:type _long r makeIfNecessary: #:type _BOOL #t))
             (and v (tell #:type _BOOL v isEditable))))
    (define/public (native-first-responder?)
      (cocoa (define w (tell tv window))
             (and w (let ([fr (tell w firstResponder)])
                      (and fr (or (= (cast fr _pointer _intptr) (cast tv _pointer _intptr))
                                  (tell #:type _BOOL fr isDescendantOf: tv)))))))
    ;; The rectangle of a cell in the table's coordinates, for hit tests: (list x y w h).
    (define/public (native-cell-rect r c)
      (cocoa (define cr (slot-rect r c)) (list (rx cr) (ry cr) (rw cr) (rh cr))))
    (define/public (native-cell-at-point x y)       ; (cons row model-column) or #f
      (cocoa (define p (make-NSPoint x y))
             (define r (tell #:type _long tv rowAtPoint: #:type _NSPoint p))
             (define c (tell #:type _long tv columnAtPoint: #:type _NSPoint p))
             (and (>= r 0) (>= c 0) (cons r (sub1 c)))))

    (define/public (release!)
      (when tv
        (hash-remove! grids (cast tv _pointer _intptr))
        (cocoa
         (tellv tv setDelegate: #f)
         (tellv tv setDataSource: #f)
         (tellv scroll removeFromSuperview)
         (tellv scroll release)                 ; frees the table
         (tellv source release))
        (set! tv #f) (set! scroll #f) (set! source #f)))

    (build!)))

(define host-panel%
  (class panel%
    (init-field on-resize)
    (super-new)
    (define/override (on-size w h) (super on-size w h) (on-resize))))

;; Plug the grid into table-document% (table-document.rkt knows no Cocoa).
(when-mac (table-view-maker (lambda (doc parent) (new table-view% [parent parent] [document doc]))))
