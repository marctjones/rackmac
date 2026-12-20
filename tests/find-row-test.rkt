#lang racket/base
;; The chrome, step 2 (docs/TEXT-ENGINE-DESIGN.md §8): the find row and the banners on Rackmac's own
;; controls, in the real main window, never shown.
;;
;; Keys are delivered as gui-lib delivers them (mred/private/wx/cocoa/window.rkt, dispatch-on-char):
;; every window from the frame down to the one with the focus is asked on-subwindow-char, the
;; frame first (which is where frame% asks its menu bar, on-menu-char), and only if none takes the
;; key is the focused window sent on-char. So a key that reaches the field here is one the menu
;; bar and every panel above it let through. The Cocoa step before that -- the menu bar's
;; performKeyEquivalent: handing a Command key to the key window's first responder
;; (wx/cocoa/menu-bar.rkt) -- is read from the source, not driven: no keystrokes are sent.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/class racket/gui/base racket/list racket/string racket/file
         "ui-harness.rkt" "../rackmac/ui/tokens.rkt"
         "../rackmac/ext/base/commands.rkt" "../rackmac/editor.rkt" "../rackmac/frame.rkt" "../rackmac/hook.rkt"
         "../rackmac/settings.rkt" "../rackmac/recovery.rkt"
         "../rackmac/ext/library/folders.rkt"
         "../rackmac/ui/controls/main.rkt" "../rackmac/ext/find/find-bar.rkt" "../rackmac/ext/session-and-file-changes/ui/change-banner.rkt"
         (only-in mred/private/wx mred->wx)
         (only-in "../rackmac/lang-plain-text.rkt" text-mode-name)
         (only-in "../rackmac/text-engine/document.rkt" engine-document-of))

(define lib-dir (make-temporary-file "rackmac-find-row~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string lib-dir)))
(setting-set! 'library-folders '())
(add-library-folder-path! lib-dir)

(define f (make-main-frame))                ; hidden: show is never called
(define (fb) (main-find-bar))
(define (field) (send (fb) get-find-field))

;; The text a test edits and reads: a plain-text tab's engine document.
(define (ed b) (engine-document-of b))
(define (doc text [from 0] [to from])
  (define b (new-buffer! "f" #:mode text-mode-name #:text text))
  (set-current-buffer! b)
  (send (ed b) set-position from to)
  b)

(define (key code #:cmd [cmd #f] #:shift [shift #f])
  (new key-event% [key-code code] [meta-down cmd] [shift-down shift]))

;; As dispatch-on-char (wx/cocoa/window.rkt) for a key sent to `receiver` while it has the
;; focus: the frame first, then each panel down to `receiver`, then `receiver` itself are asked
;; on-subwindow-char; when none takes it, `receiver` gets on-char. -> the window that took it in
;; on-subwindow-char, or 'on-char.
;;
;; The frame's step is frame%'s on-subwindow-char (mrtop.rkt): its menu bar (on-menu-char), the
;; system menu, then keyboard traversal (on-traverse-char). Traversal reads the window's focus
;; (wxtop.rkt, handle-traverse-key: get-focus-window), which is Cocoa's first responder only in
;; the key window -- and a window that is never shown is never the key window -- so here it is
;; asked as it would be with `receiver` focused: it declines a key the focused window says it
;; handles (handles-key-code), and every canvas% says so for every key (wxcanvas.rkt), which the
;; test below checks on the field itself. Only for the keys traversal looks at; any other key goes
;; through the frame's real on-subwindow-char, whatever the main window's class adds to it.
(define traversal-keys '(#\return #\tab escape #\space #\. left right up down))
(define (focused-handles? receiver e)
  (send (mred->wx receiver) handles-key-code (send e get-key-code) #f (send e get-meta-down)))
(define (frame-takes? top receiver e)
  (if (memv (send e get-key-code) traversal-keys)
      (or (send top on-menu-char e)
          (send top on-system-menu-char e)
          (and (not (focused-handles? receiver e)) (send top on-traverse-char e)))
      (send top on-subwindow-char receiver e)))
(define (deliver! receiver e)
  (define chain (let loop ([w receiver] [acc '()]) (if w (loop (send w get-parent) (cons w acc)) acc)))
  (cond
    [(frame-takes? (car chain) receiver e) (car chain)]
    [(for/first ([w (in-list (cdr chain))] #:when (send w on-subwindow-char receiver e)) w)]
    [else (send receiver on-char e) 'on-char]))

;; A clipboard of the test's own (field-clipboard), so the person's is never touched.
(define test-clipboard%
  (class object%
    (super-new)
    (define s "")
    (define/public (get-clipboard-string t) s)
    (define/public (set-clipboard-string v t) (set! s v))))

(define (field-selection) (field-selected-text (send (field) get-editor-state)))

;; ---- Command keys -------------------------------------------------------------------------------

(test-case "the menu bar has no shortcuts of its own, so it never claims a Command key"
  (define (items m)
    (append* (for/list ([i (in-list (send m get-items))])
               (cond [(is-a? i menu%) (cons i (items i))]
                     [else (list i)]))))
  (define all (append* (map (lambda (m) (cons m (items m))) (send (send f get-menu-bar) get-items))))
  (check-true (> (length all) 20) "the real menus are there")
  (for ([i (in-list all)] #:when (is-a? i selectable-menu-item<%>))
    (check-false (send i get-shortcut) (format "~a has no shortcut" (send i get-label))))
  (for ([c (in-list '(#\a #\c #\x #\v #\z))])
    (check-false (send f on-menu-char (key c #:cmd #t)) (format "Command-~a is not a menu key" c))))

(test-case "the window lets the focused field have every key: traversal and the frame step aside"
  (for ([code (list #\return #\tab 'escape #\space #\v)])
    (check-true (focused-handles? (field) (key code)) (format "the field handles ~s" code))
    (check-true (focused-handles? (field) (key code #:cmd #t)) (format "and Command-~s" code))))

(test-case "Select All, Copy, Cut, Paste and Undo act on the find field, not the document"
  (define b (doc "alpha beta alpha" 0 5))
  (show-find-bar!)
  (check-equal? (send (field) get-value) "alpha" "the selection is the query")
  (check-equal? (field-selection) "alpha" "and it is selected in the field")
  (define clip (new test-clipboard%))
  (parameterize ([field-clipboard clip])
    (check-eq? (deliver! (field) (key #\c #:cmd #t)) 'on-char "Command-C reaches the field")
    (check-equal? (send clip get-clipboard-string 0) "alpha")
    (check-eq? (deliver! (field) (key #\x #:cmd #t)) 'on-char)
    (check-equal? (send (field) get-value) "" "Command-X cut the field's text")
    (send clip set-clipboard-string "beta" 0)
    (check-eq? (deliver! (field) (key #\v #:cmd #t)) 'on-char)
    (check-equal? (send (field) get-value) "beta" "Command-V pasted into the field")
    (check-eq? (deliver! (field) (key #\a #:cmd #t)) 'on-char)
    (check-equal? (field-selection) "beta" "Command-A selected the field's text")
    (check-eq? (deliver! (field) (key #\z #:cmd #t)) 'on-char)
    (check-equal? (send (field) get-value) "" "Command-Z undid the paste, in the field")
    (check-eq? (deliver! (field) (key #\z #:cmd #t #:shift #t)) 'on-char)
    (check-equal? (send (field) get-value) "beta" "Shift-Command-Z redid it"))
  (check-equal? (buffer-string b) "alpha beta alpha" "the document's text is untouched")
  (check-equal? (list (send (ed b) get-start-position) (send (ed b) get-end-position)) '(6 10)
                "its selection is the field's match (\"beta\"), not the whole text: Select All was the field's")
  (hide-find-bar!))

(test-case "a Command key the field does not use goes to the document's keymap"
  (define b (doc "cat dog cat"))
  (show-find-bar!)
  (set-find-options! "cat")
  (check-equal? (send (fb) count-text) "2 matches")
  (deliver! (field) (key #\g #:cmd #t))           ; Find Next
  (check-equal? (send (fb) count-text) "1 of 2" "Command-G stepped from the field")
  (deliver! (field) (key #\g #:cmd #t))
  (check-equal? (send (fb) count-text) "2 of 2")
  (deliver! (field) (key #\g #:cmd #t #:shift #t))  ; Find Previous
  (check-equal? (send (fb) count-text) "1 of 2")
  ;; Command-F from the field selects the query again, ready to type over
  (deliver! (field) (key 'right))
  (check-equal? (field-selection) "")
  (deliver! (field) (key #\f #:cmd #t))
  (check-equal? (field-selection) "cat" "Command-F selected the query")
  (set-find-options! "c.t" #:regex? #t)
  (deliver! (field) (key #\g #:cmd #t))
  (deliver! (field) (key #\f #:cmd #t))
  (check-equal? (send (field) get-value) "c.t" "Command-F keeps the query, not the match it stepped to")
  ;; Command with an arrow, Home, End or Delete stays in the field: never the document's caret
  (send (ed b) set-position 4)
  (for ([code '(up down left right home end delete #\backspace)])
    (deliver! (field) (key code #:cmd #t)))
  (check-equal? (list (send (ed b) get-start-position) (send (ed b) get-end-position)) '(4 4)
                "the document's caret did not move")
  (check-equal? (buffer-string b) "cat dog cat")
  (hide-find-bar!))

;; ---- focus between the field and the document ---------------------------------------------------

(test-case "Return steps forward, Shift-Return back, in the find field"
  (define b (doc "cat cat cat"))
  (show-find-bar!)
  (set-find-options! "cat")
  (check-eq? (deliver! (field) (key #\return)) (field) "the field takes Return itself")
  (check-equal? (send (fb) count-text) "1 of 3")
  (deliver! (field) (key #\return))
  (check-equal? (send (fb) count-text) "2 of 3")
  (deliver! (field) (key #\return #:shift #t))
  (check-equal? (send (fb) count-text) "1 of 3")
  (check-equal? (list (send (ed b) get-start-position) (send (ed b) get-end-position)) '(0 3)
                "the match is selected in the document")
  (hide-find-bar!))

(test-case "Escape in either field closes the row and gives the document the keyboard"
  (for ([which (list (lambda () (field)) (lambda () (send (fb) get-replace-field)))])
    (doc "hello")
    (show-find-bar! #t)
    (define refocused #f)
    (define (spy) (set! refocused #t))
    (add-hook! 'focus-editor spy)
    (deliver! (which) (key 'escape))
    (remove-hook! 'focus-editor spy)
    (check-true refocused)
    (check-false (memq (fb) (send f get-children)))))

(test-case "only the two fields take the keyboard; Tab moves between them"
  (doc "hello")
  (show-find-bar! #t)
  (for ([c (list (send (fb) get-case-box) (send (fb) get-word-box) (send (fb) get-regex-box)
                 (send (fb) get-selection-box) (send (fb) get-advanced-button))])
    (check-false (send c focusable?) (format "~a is clicked, never focused" (send c get-label))))
  (check-equal? (focus-order f) (list (field) (send (fb) get-replace-field))
                "nothing else in the window is in the Tab order")
  (define went #f)
  (parameterize ([focus-mover (lambda (c) (set! went c))])
    (deliver! (field) (key #\tab))
    (check-eq? went (send (fb) get-replace-field))
    (deliver! (send (fb) get-replace-field) (key #\tab #:shift #t))
    (check-eq? went (field)))
  (hide-find-bar!))

(test-case "the count's color follows what it says, and its width never changes"
  (doc "abc")
  (define count (for/first ([c (in-list (send (car (send (fb) get-children)) get-children))]
                            #:when (is-a? c bar-label-control%)) c))
  (define w (send count min-width))
  (set-find-options! "zzz")
  (check-equal? (send count get-role) 'error)
  (check-equal? (send count get-label) "No matches")
  (set-find-options! "b")
  (check-equal? (send count get-role) 'accent)
  (check-equal? (send count min-width) w))

;; ---- the banners --------------------------------------------------------------------------------

(test-case "a banner's sentence never makes it wider"
  (define banner (new change-banner% [parent (new frame% [label "b"])]))
  (define label (car (send banner get-children)))
  (define w (send label min-width))
  (send label set-label (string-join (make-list 40 "a long sentence") " "))
  (check-equal? (send label min-width) w)
  (check-true (send label stretchable-width)))

;; ---- the recovery dialog ------------------------------------------------------------------------

(test-case "the recovery dialog: OK is the default, a checkbox turns one document to Discard"
  (define snaps (list (snapshot "a" #f "One" 'text-mode 0 0 "one" #f #f #f)
                      (snapshot "b" #f "Two" 'text-mode 0 0 "two" #f #f #f)))
  (define-values (dlg decisions boxes ok) (make-recovery-dialog snaps))
  (check-true (send ok default-button?))
  (check-equal? (focus-order dlg) (append boxes (list ok)))
  (check-equal? (sort (decisions) string<? #:key car) '(("a" . restore) ("b" . restore)))
  (send (cadr boxes) press!)
  (check-equal? (sort (decisions) string<? #:key car) '(("a" . restore) ("b" . discard)))
  ;; Return in a checkbox finds OK as the window's default button and presses it
  (check-true (press-default! (car boxes)) "Return in a checkbox presses OK"))

;; ---- the two new controls -----------------------------------------------------------------------

(define painters
  (list (list "icon button" 34 28 (lambda (g w h st) (draw-icon-button g w h "arrow-down" st)))))
(define (paint p st #:scale [scale 1.0])
  (render-bitmap (second p) (third p) (lambda (dc) ((fourth p) dc (second p) (third p) st))
                 #:scale scale #:background (token 'surface)))
(define (same-pixels? a b) (equal? (bitmap-colors a) (bitmap-colors b)))

(test-case "the icon button draws light and dark, 1x and 2x, with states and focus"
  (define p (car painters))
  (for* ([app appearances] [scale scales])
    (with-appearance app
      (lambda ()
        (define bm (paint p plain-state #:scale scale))
        (write-tour-png! (format "control-icon-button-~a-~ax" app scale) bm)
        (check-true (>= (ink-contrast bm (token-hex 'surface)) 4.5) (format "the icon reads (~a, ~ax)" app scale))
        (define ring (paint p (cstate #f #f #t #t)))
        (check-not-false (hash-ref (bitmap-colors ring) (token-hex 'accent) #f) "focus in the accent"))))
  (check-false (same-pixels? (paint p (cstate #t #f #f #t)) (paint p plain-state)) "hover")
  (check-false (same-pixels? (paint p (cstate #t #t #f #t)) (paint p plain-state)) "pressed")
  (check-false (same-pixels? (paint p (cstate #f #f #f #f)) (paint p plain-state)) "disabled"))

(test-case "the icon button presses on a click and Space, and refuses an unknown icon"
  (define fr (new frame% [label "i"] [width 100] [height 60]))
  (define seen '())
  (define b (new icon-button-control% [parent fr] [icon "x"] [label "Close"]
                 [callback (lambda (c e) (set! seen (cons (send e get-event-type) seen)))]))
  (send fr reflow-container)
  (send b on-event (new mouse-event% [event-type 'left-down] [x 10] [y 10] [left-down #t]))
  (send b on-event (new mouse-event% [event-type 'left-up] [x 10] [y 10]))
  (send b on-char (key #\space))
  (check-equal? seen '(button button))
  (check-equal? (send b get-label) "Close")
  (check-exn exn:fail? (lambda () (new icon-button-control% [parent fr] [icon "no-such-icon"]))))

(test-case "the bar label: its role changes its color, and long text is shortened, not cut"
  (define (paint-label s role w)
    (render-bitmap w 20 (lambda (dc) (draw-label dc w 20 s plain-state #:role role)) #:background (token 'surface)))
  (check-false (same-pixels? (paint-label "No matches" 'error 120) (paint-label "No matches" 'accent 120)))
  (check-not-false (hash-ref (bitmap-colors (paint-label "No matches" 'error 120)) (token-hex 'error) #f))
  (define fr (new frame% [label "l"]))
  (define l (new bar-label-control% [parent fr] [label "x"] [min-width 50]))
  (send l set-label (make-string 200 #\m))
  (check-equal? (send l min-width) 50)
  (check-false (send l focusable?)))
