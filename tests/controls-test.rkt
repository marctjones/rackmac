#lang racket/base
;; Rackmac's own controls (rackmac/ui/controls/, #536, docs/TEXT-ENGINE-DESIGN.md §8 "The chrome"):
;; how each draws in every state, light and dark, 1x and 2x (rendered to bitmaps, never shown), and
;; how each behaves under the mouse and the keyboard, driven with constructed events -- never real
;; keystrokes. Windows here are never shown; a frame laid out with reflow-container gives the
;; controls their sizes.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/class racket/gui/base racket/list
         "ui-harness.rkt" "../rackmac/ui/tokens.rkt" "../rackmac/ui/controls/main.rkt"
         (only-in "../rackmac/ui/gfx.rkt" measure-gfx))

;; ---- events --------------------------------------------------------------------------------------

(define (key code #:shift [shift #f] #:cmd [cmd #f] #:opt [opt #f] #:ctrl [ctrl #f])
  (new key-event% [key-code code] [shift-down shift] [meta-down cmd] [alt-down opt] [control-down ctrl]))
(define (press! c code #:shift [shift #f] #:cmd [cmd #f] #:opt [opt #f] #:ctrl [ctrl #f])
  (send c on-char (key code #:shift shift #:cmd cmd #:opt opt #:ctrl ctrl)))
(define (type! c s) (for ([ch (in-string s)]) (press! c ch)))
(define (mouse type x y #:left [left #f] #:shift [shift #f])
  (new mouse-event% [event-type type] [x x] [y y] [left-down left] [shift-down shift]))
(define (click! c x y)
  (send c on-event (mouse 'left-down x y #:left #t))
  (send c on-event (mouse 'left-up x y)))

;; A callback that records each event type it hears.
(define (recorder) (let ([seen '()]) (values (lambda (c e) (set! seen (cons (send e get-event-type) seen)))
                                             (lambda () (reverse seen)))))

(define (fresh-frame) (new frame% [label "controls"] [width 400] [height 300]))
(define (laid-out! f) (send f reflow-container) f)

;; ---- drawing ---------------------------------------------------------------------------------------

(define focused (cstate #f #f #t #t))
(define hovered (cstate #t #f #f #t))
(define pressed (cstate #t #t #f #t))
(define disabled (cstate #f #f #f #f))

;; Every control's drawing function at w x h, by name.
(define painters
  (list (list "label" 120 20 (lambda (g w h st) (draw-label g w h "Font size" st)))
        (list "button" 110 28 (lambda (g w h st) (draw-button g w h "Edit as Code" st)))
        (list "default button" 110 28 (lambda (g w h st) (draw-button g w h "Close" st #:default? #t)))
        (list "checkbox" 150 22 (lambda (g w h st) (draw-checkbox g w h "Spell check" #f st)))
        (list "checked" 150 22 (lambda (g w h st) (draw-checkbox g w h "Spell check" #t st)))
        (list "chooser" 200 28 (lambda (g w h st) (draw-chooser g w h "Theme" '("System" "Light" "Dark") 1 st)))
        (list "field" 200 28 (lambda (g w h st) (draw-text-field g w h "Width" "72" 0 0 2 2 st)))
        (list "tabs" 220 30 (lambda (g w h st) (draw-tabs g w h '("General" "Editor") 0 #f st)))
        (list "list" 200 96 (lambda (g w h st) (draw-list g w h '("One" "Two" "Three") 0 1 #f st)))
        (list "list with columns" 320 120
              (lambda (g w h st)
                (draw-list g w h '(("Save" "File" "⌘S") ("Save As…" "File" "⇧⌘S") ("Undo" "Edit" "⌘Z")) 0 1 #f st
                           #:columns '("Command" "Category" "Shortcut") #:fixed '(80 70))))))

(define (paint p st #:scale [scale 1.0])
  (render-bitmap (second p) (third p) (lambda (dc) ((fourth p) dc (second p) (third p) st))
                 #:scale scale #:background (token 'surface)))
(define (same-pixels? a b) (equal? (bitmap-colors a) (bitmap-colors b)))

(test-case "every control draws, light and dark, 1x and 2x, with readable text"
  (for* ([app appearances] [scale scales] [p painters])
    (with-appearance app
      (lambda ()
        (define bm (paint p plain-state #:scale scale))
        (write-tour-png! (format "control-~a-~a-~ax" (first p) app scale) bm)
        (check-true (> (hash-count (bitmap-colors bm)) 2) (format "~a draws something (~a, ~ax)" (first p) app scale))
        (check-true (>= (ink-contrast bm (token-hex 'surface)) 4.5)
                    (format "~a's text reads at 4.5:1 (~a, ~ax)" (first p) app scale))))))

(test-case "keyboard focus is shown, in the accent, on every control that takes it"
  (for* ([app appearances] [p painters] #:unless (equal? (first p) "label"))
    (with-appearance app
      (lambda ()
        (define bm (paint p focused))
        (check-false (same-pixels? bm (paint p plain-state)) (format "~a looks focused (~a)" (first p) app))
        (check-not-false (hash-ref (bitmap-colors bm) (token-hex 'accent) #f)
                         (format "~a's focus is drawn in the accent (~a)" (first p) app))))))

(test-case "disabled looks different from enabled, and focus is not drawn when disabled"
  (for ([p painters])
    (check-false (same-pixels? (paint p disabled) (paint p plain-state)) (format "~a disabled" (first p)))
    (check-true (same-pixels? (paint p (cstate #f #f #t #f)) (paint p disabled))
                (format "~a: no ring while disabled" (first p)))))

(test-case "hover and pressed change a button, a checkbox and a chooser"
  (for ([name '("button" "default button" "chooser")])
    (define p (assoc name painters))
    (check-false (same-pixels? (paint p pressed) (paint p plain-state)) (format "~a pressed" name)))
  (for ([name '("button" "checkbox" "chooser")])
    (define p (assoc name painters))
    (check-false (same-pixels? (paint p hovered) (paint p plain-state)) (format "~a hovered" name))))

(test-case "text too wide is shortened with an ellipsis, never cut"
  (define g (measure-gfx))
  (check-equal? (fit-text g "short" 500) "short")
  (define t (fit-text g "A label far too long for the room it is given" 80))
  (check-regexp-match #rx"…$" t)
  (check-true (<= (let-values ([(w h) (text-size g t)]) w) 80)))

;; ---- the label ---------------------------------------------------------------------------------------

(test-case "a label sizes itself to its text, takes no focus, and answers get-label"
  (define f (fresh-frame))
  (define l (new label-control% [parent f] [label "Set by init.rkt"]))
  (check-equal? (send l get-label) "Set by init.rkt")
  (check-false (send l focusable?))
  (define w0 (send l min-width))
  (send l set-label "Set by init.rkt, line 2")
  (check-true (> (send l min-width) w0)))

;; ---- the button ----------------------------------------------------------------------------------------

(test-case "a button: a click, Space and command run its callback with a 'button event"
  (define-values (cb seen) (recorder))
  (define f (laid-out! (fresh-frame)))
  (define b (new button-control% [parent f] [label "Show"] [callback cb]))
  (send f reflow-container)
  (click! b 10 10)
  (press! b #\space)
  (send b command (new control-event% [event-type 'button]))
  (check-equal? (seen) '(button button button))
  (check-equal? (send b get-label) "Show"))

(test-case "a click released outside the button does nothing"
  (define-values (cb seen) (recorder))
  (define f (fresh-frame))
  (define b (new button-control% [parent f] [label "Show"] [callback cb]))
  (send f reflow-container)
  (send b on-event (mouse 'left-down 10 10 #:left #t))
  (send b on-event (mouse 'left-up 500 10))
  (check-equal? (seen) '()))

;; ---- the checkbox ----------------------------------------------------------------------------------------

(test-case "a checkbox toggles on a click or Space, with a 'check-box event; set-value is quiet"
  (define-values (cb seen) (recorder))
  (define f (fresh-frame))
  (define c (new checkbox-control% [parent f] [label "Wrap"] [callback cb]))
  (send f reflow-container)
  (check-false (send c get-value))
  (click! c 5 8)
  (check-true (send c get-value))
  (press! c #\space)
  (check-false (send c get-value))
  (send c set-value #t)
  (check-true (send c get-value))
  (check-equal? (seen) '(check-box check-box)))

;; ---- the chooser ----------------------------------------------------------------------------------------

(test-case "a chooser: Up and Down step through the choices, each a 'choice event"
  (define-values (cb seen) (recorder))
  (define f (fresh-frame))
  (define c (new chooser-control% [parent f] [label "Theme"] [choices '("System" "Light" "Dark")]
                 [selection 0] [callback cb]))
  (check-equal? (send c get-string-selection) "System")
  (press! c 'down) (press! c 'down) (press! c 'down)
  (check-equal? (send c get-selection) 2 "stops at the last")
  (press! c 'up)
  (check-equal? (send c get-string-selection) "Light")
  (check-equal? (seen) '(choice choice choice))
  (send c set-selection 0)
  (check-equal? (seen) '(choice choice choice) "set-selection is quiet")
  (check-equal? (send c get-label) "Theme")
  (check-equal? (send c find-string "Dark") 2)
  (check-equal? (send c get-number) 3))

(test-case "a chooser opens its list on Space or a click, and choosing from it is a 'choice event"
  (define-values (cb seen) (recorder))
  (define f (fresh-frame))
  (define c (new chooser-control% [parent f] [label #f] [choices '("A4" "Letter")] [callback cb]))
  (send f reflow-container)
  (define shown #f)
  (parameterize ([chooser-menu-shower (lambda (chooser menu x y) (set! shown menu))])
    (press! c #\space)
    (check-not-false shown)
    (define items (send shown get-items))
    (check-equal? (map (lambda (i) (send i get-label)) items) '("A4" "Letter"))
    (check-true (send (first items) is-checked?) "the current choice is checked")
    (send (second items) command (new control-event% [event-type 'menu]))
    (set! shown #f)
    (click! c 20 10)
    (check-not-false shown "a click on the box opens it too"))
  (check-equal? (send c get-string-selection) "Letter")
  (check-equal? (seen) '(choice)))

(test-case "a chooser's choices can be replaced"
  (define f (fresh-frame))
  (define c (new chooser-control% [parent f] [choices '("a" "b" "c")] [selection 2]))
  (send c set-choices! '("x" "y"))
  (check-equal? (send c get-string-selection) "x"))

;; ---- the text field: its model ----------------------------------------------------------------------------

(test-case "field model: typing, moving, selecting and deleting"
  (define s0 (make-field-state "hello world"))
  (check-equal? (field-caret s0) 11 "the caret starts at the end")
  (define s1 (field-insert s0 "!"))
  (check-equal? (field-text s1) "hello world!")
  (define s2 (field-move (field-move s1 'start) 'word-right))
  (check-equal? (field-caret s2) 5)
  (define s3 (field-move s2 'word-right #:extend? #t))
  (check-equal? (field-selected-text s3) " world")
  (check-equal? (field-text (field-delete s3 'back)) "hello!" "Delete takes the selection")
  (check-equal? (field-caret (field-move s3 'left)) 5 "Left on a selection goes to its start")
  (check-equal? (field-text (field-delete (field-move s1 'end) 'word-back)) "hello " "the word and the punctuation after it")
  (check-equal? (field-text (field-delete (field-move s1 'start) 'forward)) "ello world!")
  (check-equal? (field-text (field-delete s1 'to-start)) "")
  (check-equal? (field-selected-text (field-select-all s1)) "hello world!")
  (check-equal? (field-text (field-delete (field-move s1 'start) 'back)) "hello world!" "nothing before the start"))

(test-case "field model: one line, so line breaks and tabs become spaces"
  (check-equal? (field-text (make-field-state "a\nb")) "a b")
  (check-equal? (field-text (field-insert (make-field-state "") "x\r\n\ty")) "x y"))

(test-case "field model: undo and redo; typing close together is one step"
  (define s (for/fold ([s (make-field-state "")]) ([ch "abc"] [t (in-naturals)])
              (field-insert s (string ch) #:time (* t 100))))
  (check-equal? (field-text s) "abc")
  (define u (field-undo s))
  (check-equal? (field-text u) "" "one undo takes the whole word")
  (check-equal? (field-text (field-redo u)) "abc")
  (check-equal? (field-text (field-undo (make-field-state "x"))) "x" "nothing to undo"))

(test-case "field model: placing the caret, and Shift-click extending"
  (define s (field-place (make-field-state "abcdef") 2))
  (check-equal? (field-caret s) 2)
  (check-equal? (field-selected-text (field-place s 5 #:extend? #t)) "cde")
  (check-equal? (field-caret (field-place s 99)) 6 "clamped to the end"))

(define (text-width-of g s) (let-values ([(w h) (text-size g s)]) w))
(test-case "field scrolling: the caret stays in view, by whole characters"
  (define g (measure-gfx))
  (define s (make-string 200 #\m))
  (define f (field-first-visible g s 0 200 100))
  (check-true (> f 0))
  (check-true (<= (text-width-of g (substring s f 200)) 100))
  (check-true (> (text-width-of g (substring s (sub1 f) 200)) 100) "the least scroll that shows the caret")
  (check-equal? (field-first-visible g s f 0 100) 0 "back to the start when the caret is")
  (check-equal? (field-first-visible g "short" 3 5 100) 0 "short text is shown whole")
  (define e (field-visible-end g s 0 100))
  (check-true (<= (text-width-of g (substring s 0 e)) 100))
  (check-true (> (text-width-of g (substring s 0 (add1 e))) 100)))

;; ---- the text field: the control -------------------------------------------------------------------------

(define (field #:value [v ""] #:callback [cb (lambda (c e) (void))])
  (define f (fresh-frame))
  (define t (new text-field-control% [parent f] [label "Name"] [init-value v] [callback cb]))
  (send f reflow-container)
  t)

(test-case "typing into a field, with a 'text-field event for each change and 'text-field-enter on Return"
  (define-values (cb seen) (recorder))
  (define t (field #:callback cb))
  (type! t "Hi")
  (check-equal? (send t get-value) "Hi")
  (press! t #\backspace)
  (check-equal? (send t get-value) "H")
  (press! t #\return)
  (check-equal? (seen) '(text-field text-field text-field text-field-enter))
  (send t set-value "quiet")
  (check-equal? (send t get-value) "quiet")
  (check-equal? (length (seen)) 4 "set-value is quiet"))

(test-case "a field's keys: arrows, Shift, Option and Command; Select All; Undo"
  (define t (field #:value "one two three"))
  (press! t 'left #:opt #t)
  (press! t 'left #:opt #t #:shift #t)
  (press! t #\backspace)
  (check-equal? (send t get-value) "one three")
  (press! t #\a #:cmd #t)
  (type! t "x")
  (check-equal? (send t get-value) "x" "typing replaces Select All's selection")
  (press! t #\z #:cmd #t)
  (check-equal? (send t get-value) "one three")
  (press! t #\z #:cmd #t #:shift #t)
  (check-equal? (send t get-value) "x")
  (press! t 'left #:cmd #t)
  (press! t #\rubout)
  (check-equal? (send t get-value) "" "forward Delete at the start")
  (press! t #\e #:ctrl #t)
  (check-equal? (send t get-value) "" "Control keys are not Emacs moves; they type nothing"))

;; A clipboard of the test's own, so the person's is never touched.
(define fake-clipboard%
  (class object% (super-new)
    (define s #f)
    (define/public (get-clipboard-string t) (or s ""))
    (define/public (set-clipboard-string v t) (set! s v))))

(test-case "a field's Cut, Copy and Paste go through the clipboard"
  (parameterize ([field-clipboard (new fake-clipboard%)])
    (define t (field #:value "alpha beta"))
    (press! t 'left #:opt #t #:shift #t)
    (press! t #\c #:cmd #t)
    (check-equal? (send (field-clipboard) get-clipboard-string 0) "beta")
    (press! t #\x #:cmd #t)
    (check-equal? (send t get-value) "alpha ")
    (press! t 'left #:cmd #t)
    (press! t #\v #:cmd #t)
    (check-equal? (send t get-value) "betaalpha ")))

(test-case "reaching a field by Tab selects its text; a click places the caret"
  (define t (field #:value "abc"))
  (send t on-tab-in)
  (check-equal? (field-selected-text (send t get-editor-state)) "abc")
  (send t on-event (mouse 'left-down 0 10 #:left #t))
  (check-equal? (field-caret (send t get-editor-state)) 0 "a click left of the text: the start"))

;; ---- the list --------------------------------------------------------------------------------------------------

(test-case "a list: keys move the selection, each a 'list-box event; Return is 'list-box-dclick"
  (define-values (cb seen) (recorder))
  (define f (fresh-frame))
  (define l (new list-control% [parent f] [choices (for/list ([i 40]) (format "Row ~a" i))] [callback cb]))
  (send f reflow-container)
  (press! l 'down)
  (check-equal? (send l get-selection) 0)
  (press! l 'down)
  (check-equal? (send l get-string-selection) "Row 1")
  (press! l 'end)
  (check-equal? (send l get-selection) 39)
  (check-true (> (send l get-top-row) 0) "the selection is scrolled into view")
  (check-true (< (- 39 (send l get-top-row)) (list-visible-rows (send l get-height))))
  (press! l 'home)
  (check-equal? (send l get-top-row) 0)
  (press! l #\return)
  (check-equal? (seen) '(list-box list-box list-box list-box list-box-dclick)))

(test-case "a list: a click selects the row under it; a second click soon after is a double click"
  (define-values (cb seen) (recorder))
  (define f (fresh-frame))
  (define l (new list-control% [parent f] [choices '("a" "b" "c")] [callback cb]))
  (send f reflow-container)
  (define y (+ 1 4 (* 1 (list-row-height)) 3))   ; inside row 1 (border, list-pad, one row)
  (click! l 20 y)
  (check-equal? (send l get-selection) 1)
  (click! l 20 y)
  (check-equal? (seen) '(list-box list-box-dclick))
  (click! l 20 (- (send l get-height) 2))
  (check-equal? (send l get-selection) 1 "a click below the last row selects nothing"))

(test-case "a list scrolls by whole rows with the wheel, and set-selection is quiet"
  (define-values (cb seen) (recorder))
  (define f (fresh-frame))
  (define l (new list-control% [parent f] [choices (for/list ([i 40]) (format "Row ~a" i))] [callback cb]))
  (send f reflow-container)
  (press! l 'wheel-down) (press! l 'wheel-down)
  (check-equal? (send l get-top-row) 2)
  (press! l 'wheel-up) (press! l 'wheel-up) (press! l 'wheel-up)
  (check-equal? (send l get-top-row) 0)
  (send l set-selection 30)
  (check-equal? (seen) '())
  (send l set '("only"))
  (check-equal? (send l get-number) 1)
  (check-false (send l get-selection) "a selection past the new rows is dropped"))

;; ---- the list with columns (the picker's, #546) -------------------------------------------------------------------

(test-case "column-layout: the first column takes what the others leave, against the right edge"
  (define one (column-layout 300 1 '() #f))
  (check-equal? (map car one) '(12))
  (define three (column-layout 600 3 '(120 100) #f))
  (check-equal? (map car three) '(12 368 488) "columns 2 and 3 end at the right inset")
  (check-true (< (+ (car (first three)) (cadr (first three))) (car (second three))) "no overlap")
  (define with-bar (column-layout 600 3 '(120 100) #t))
  (check-true (< (car (third with-bar)) (car (third three))) "the scroll bar's lane is kept free")
  (check-equal? (map car (column-layout 600 3 '() #f)) '(12 348 468) "the default width is 120"))

(test-case "a list with columns: rows of cells, a header, and clicks measured from below it"
  (define-values (cb seen) (recorder))
  (define f (fresh-frame))
  (define l (new list-control% [parent f] [callback cb] [columns '("Name" "Where")] [fixed '(100)]
                 [choices '(("a" "x") ("b" "y") "c")]))
  (send f reflow-container)
  (check-equal? (send l get-number) 3)
  (check-equal? (send l get-row 1) '("b" "y"))
  (check-equal? (send l get-row 2) '("c") "a bare string is a row of one cell")
  (check-equal? (send l get-string 1) "b" "get-string is the first column")
  (define y1 (+ 1 (list-row-height) 4 (* 1 (list-row-height)) 3))   ; border, header, list-pad, row 0, inside row 1
  (click! l 20 y1)
  (check-equal? (send l get-selection) 1)
  (click! l 20 5)
  (check-equal? (send l get-selection) 1 "a click in the header selects nothing")
  (check-equal? (seen) '(list-box))
  (check-equal? (list-visible-rows 200 #:header? #t) (sub1 (list-visible-rows 200)) "the header takes a row")
  (send l set '(("only" "one")))
  (check-equal? (send l get-selection) #f "a selection past the new rows is dropped"))

(test-case "a list with columns draws its header and cells: differs from the same rows without"
  (define rows '(("Save" "File") ("Undo" "Edit")))
  (define (img cols)
    (render-bitmap 240 100 (lambda (dc) (draw-list dc 240 100 rows 0 0 #f plain-state #:columns cols #:fixed '(80)))
                   #:background (token 'surface)))
  (check-false (same-pixels? (img '("Command" "Category")) (img #f)) "a header changes the picture")
  (check-false (same-pixels? (img '("Command" "Category")) (img '("Name" "Where"))) "its labels are drawn"))

;; ---- the tabs --------------------------------------------------------------------------------------------------

(test-case "tabs: Left, Right and a click choose a tab, each a 'tab-panel event"
  (define-values (cb seen) (recorder))
  (define f (fresh-frame))
  (define t (new tabs-control% [parent f] [choices '("General" "Editor" "Publishing")] [callback cb]))
  (send f reflow-container)
  (press! t 'right) (press! t 'right) (press! t 'right)
  (check-equal? (send t get-selection) 2)
  (press! t 'left)
  (check-equal? (send t get-item-label (send t get-selection)) "Editor")
  (define first-tab (first (tabs-layout '("General" "Editor" "Publishing"))))
  (click! t (+ (first first-tab) 4) 10)
  (check-equal? (send t get-selection) 0)
  (check-equal? (seen) '(tab-panel tab-panel tab-panel tab-panel)))

;; ---- the Tab order, Return and Escape ---------------------------------------------------------------------

(define (make-window)
  (define d (new (class dialog% (super-new)
                   (define closed? #f)
                   (define/public (was-closed?) closed?)
                   (define/augment (on-close) (set! closed? #t)))
                 [label "order"] [width 400] [height 300]))
  (define row (new horizontal-panel% [parent d]))
  (define lbl (new label-control% [parent row] [label "Name"]))
  (define name (new text-field-control% [parent row]))
  (define off (new checkbox-control% [parent d] [label "Off"] [enabled #f]))
  (define hidden-panel (new vertical-panel% [parent d]))
  (define hidden (new button-control% [parent hidden-panel] [label "Hidden"]))
  (send d delete-child hidden-panel)     ; no longer shown in the window
  (define on (new checkbox-control% [parent d] [label "On"]))
  (define buttons (new horizontal-panel% [parent d]))
  (define pressed '())
  (define other (new button-control% [parent buttons] [label "Other"]
                     [callback (lambda (b e) (set! pressed (cons 'other pressed)))]))
  (define close (new button-control% [parent buttons] [label "Close"] [default? #t]
                     [callback (lambda (b e) (set! pressed (cons 'close pressed)))]))
  (send d reflow-container)
  (values d (list name on other close) (lambda () pressed) lbl off hidden))

(test-case "Tab visits the window's controls in tree order: shown, enabled and focusable only"
  (define-values (d order pressed lbl off hidden) (make-window))
  (check-equal? (focus-order d) order)
  (define went '())
  (parameterize ([focus-mover (lambda (c) (set! went (cons c went)))])
    (press! (first order) #\tab)
    (press! (second order) #\tab)
    (press! (fourth order) #\tab)
    (press! (first order) #\tab #:shift #t))
  (check-equal? (reverse went) (list (second order) (third order) (first order) (fourth order))
                "forward, forward, wrapping to the first, and Shift-Tab wrapping back to the last"))

(test-case "a window can be given its own Tab order"
  (define-values (d order pressed lbl off hidden) (make-window))
  (set-focus-order! d (list (fourth order) off (first order)))
  (check-equal? (focus-order d) (list (fourth order) (first order)) "the disabled one is still skipped")
  (set-focus-order! d #f)
  (check-equal? (focus-order d) order))

(test-case "Return presses the default button, except in a text field, which takes it itself"
  (define-values (d order pressed lbl off hidden) (make-window))
  (press! (second order) #\return)
  (check-equal? ((lambda () (pressed))) '(close))
  (press! (first order) #\return)
  (check-equal? (pressed) '(close) "the field's own Return")
  (press! (third order) #\space)
  (check-equal? (pressed) '(other close) "Space presses the focused button"))

(test-case "Escape closes a dialog"
  (define-values (d order pressed lbl off hidden) (make-window))
  (send d show #f)
  (press! (second order) 'escape)
  (check-true (send d was-closed?)))

(test-case "a titled group: its title first, bold; get-label answers it"
  (define f (fresh-frame))
  (define gp (new group-panel% [parent f] [label "Appearance"]))
  (check-equal? (send gp get-label) "Appearance")
  (define title (first (send gp get-children)))
  (check-true (is-a? title label-control%))
  (check-equal? (send title get-label) "Appearance"))

(test-case "controls size themselves before they are shown"
  (define f (fresh-frame))
  (for ([c (list (new label-control% [parent f] [label "x"]) (new button-control% [parent f] [label "OK"])
                 (new checkbox-control% [parent f] [label "x"]) (new chooser-control% [parent f] [choices '("x")])
                 (new text-field-control% [parent f]) (new tabs-control% [parent f] [choices '("x")]))])
    (define-values (w h) (send c get-graphical-min-size))
    (check-true (and (> w 0) (> h 0)) (format "~a" c))))
