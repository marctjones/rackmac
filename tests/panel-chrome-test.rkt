#lang racket/base
;; The chrome, step 5 (docs/TEXT-ENGINE-DESIGN.md §8; #553): panels on Rackmac's own controls.
;; - no native control is left in a panel, its dialog, or a provider's tab;
;; - a panel drawn light and dark, 1x and 2x: its title, its rows (the selected row's fill and
;;   accent marker), its detail and its buttons, in the theme's colors (rendered to a bitmap from
;;   each control's own drawing, never shown);
;; - #549: Command-S with a document provider's rows focused saves, as File > Save does. Keys are
;;   delivered as gui-lib's dispatch-on-char does (tests/find-row-test.rkt says how): the frame's
;;   on-subwindow-char (its menu bar first), each panel down to the control, then its on-char.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class racket/gui/base racket/list racket/file racket/runtime-path
         "ui-harness.rkt"
         "../rackmac/panel.rkt" "../rackmac/panels.rkt" "../rackmac/hook.rkt"
         "../rackmac/ui/panel-view.rkt" "../rackmac/ui/tokens.rkt" "../rackmac/ui/controls/main.rkt" "../rackmac/ui/controls/text-block.rkt"
         (only-in "../rackmac/ui/gfx.rkt" call-with-translation ->gfx)
         (only-in "../rackmac/ui/bench-table.rkt" bench-table%)
         (only-in "../rackmac/editor.rkt" current-document set-current-buffer! open-file! kill-buffer!)
         (only-in "../rackmac/eval.rkt" load-extension!)
         (only-in "../rackmac/owner.rkt" unload-extension!)
         "../rackmac/commands.rkt"
         (only-in "../rackmac/frame.rkt" make-main-frame main-document-view))

(define (key code #:cmd [cmd #f] #:shift [shift #f])
  (new key-event% [key-code code] [meta-down cmd] [shift-down shift]))

;; As dispatch-on-char, for a key that is not one keyboard traversal reads (find-row-test.rkt's
;; deliver! for such keys): the window that took it in on-subwindow-char, or 'on-char.
(define (deliver! receiver e)
  (define chain (let loop ([w receiver] [acc '()]) (if w (loop (send w get-parent) (cons w acc)) acc)))
  (cond
    [(send (car chain) on-subwindow-char receiver e) (car chain)]
    [(for/first ([w (in-list (cdr chain))] #:when (send w on-subwindow-char receiver e)) w)]
    [else (send receiver on-char e) 'on-char]))

;; ---- a panel with every part ---------------------------------------------------------------------

(define rows-now
  (list (row 'a '("File the motion" "J. Roe") 'A)
        (row 'b '("Call the client back" "A. Doe") 'B #:children (list (row 'b1 '("About the lease" "A. Doe") 'B1)))))
(define p
  (register-panel! 'chrome-test
                   #:title "Tasks"
                   #:view (tree-view #:columns '("Task" "By")
                                     #:rows (lambda () rows-now)
                                     #:detail (lambda (r) (format "Detail of ~a, which is long enough to wrap onto a second line in a slot." (row-key r)))
                                     #:note (lambda () "3 tasks")
                                     #:filters (list (cons "All" (lambda (r) #t)) (cons "Mine" (lambda (r) #t))))
                   #:actions (list (panel-action "Open" void #:default? #t) (panel-action "Done" void))))

(define fr (new frame% [label "chrome test"] [width 320] [height 480]))   ; never shown
(define pv (new panel-view% [parent fr] [panel p]))
(send fr reflow-container)

;; A window that is a native control: anything that is not a layout panel, a canvas, or one of
;; Rackmac's own controls.
(define (native? w) (and (not (is-a? w area-container<%>)) (not (is-a? w canvas%))))
(define (leaves w)
  (if (is-a? w area-container<%>) (append-map leaves (send w get-children)) (list w)))

(test-case "no native control is left in a panel: title, filter, rows, detail, note and buttons are Rackmac's"
  (define cs (send pv panel-controls))
  (check-equal? (filter native? cs) '())
  (check-true (andmap control? cs) "every part is a control% (a canvas drawing through ui/gfx.rkt)")
  (check-true (is-a? (send pv get-list) panel-list%))
  (check-true (is-a? (send pv get-filter-choice) chooser-control%))
  (check-equal? (length (filter (lambda (c) (is-a? c button-control%)) cs)) 2)
  (check-false (for/or ([c cs] #:when (is-a? c button-control%)) (send c focusable?))
               "the buttons take no focus, as the find row's: the keyboard stays in the rows"))

(test-case "no native control in a 'dialog panel's dialog, Close included, nor on the bench"
  (register-panel! 'chrome-form #:title "Options" #:place 'dialog
                   #:view (form-view #:fields (list (panel-field 'x "Wrap" #:kind 'check #:get (lambda () #t) #:set! void)
                                                    (panel-field 'y "Name" #:kind 'text #:get (lambda () "a") #:set! void)
                                                    (panel-field 'z "Size" #:kind 'choice #:choices '((s . "Small") (l . "Large"))
                                                                 #:get (lambda () 's) #:set! void))))
  (define-values (dlg fv) (make-panel-dialog 'chrome-form))
  (check-equal? (filter native? (leaves dlg)) '())
  (define close (findf (lambda (c) (and (is-a? c button-control%) (equal? (send c get-label) "Close"))) (leaves dlg)))
  (check-not-false close "Close is Rackmac's own button")
  (check-true (send close default-button?) "and the dialog's default: Return closes it")
  (send fv dispose!)
  (unregister-panel! 'chrome-form)
  (register-panel! 'chrome-side #:title "Side" #:place 'sidebar #:view (list-view #:rows (lambda () rows-now)))
  (define holder (new frame% [label "bench"]))
  (define sv (make-sidebar-panel-view holder 'chrome-side))
  (check-equal? (filter native? (leaves holder)) '())
  (check-true (is-a? (send sv get-list) bench-table%))
  (send sv dispose!)
  (unregister-panel! 'chrome-side))

;; ---- drawn ---------------------------------------------------------------------------------------

;; The panel as a person sees it: every control drawn by its own draw-control at its laid-out place,
;; on the window's ground (the slot's paper, 'surface).
(define (render-panel v #:scale [scale 1.0])
  (define-values (pw ph) (send v get-client-size))
  (define (offset w)
    (let loop ([w w] [x 0] [y 0])
      (if (or (not w) (eq? w v)) (values x y) (loop (send w get-parent) (+ x (send w get-x)) (+ y (send w get-y))))))
  (render-bitmap pw ph #:scale scale #:background (token 'surface)
                 (lambda (dc)
                   (for ([c (in-list (send v panel-controls))] #:when (send c is-shown?))
                     (define-values (x y) (offset c))
                     (call-with-translation (->gfx dc) x y
                       (lambda () (send c draw-control (->gfx dc) (send c get-width) (send c get-height) (send c control-state))))))))

(define (where c)
  (let loop ([w c] [x 0] [y 0])
    (if (or (not w) (eq? w pv)) (values x y) (loop (send w get-parent) (+ x (send w get-x)) (+ y (send w get-y))))))

(test-case "a panel drawn light and dark, 1x and 2x: the theme's ground, rows, selection, detail and buttons"
  (send pv select-key! 'b)
  (define lst (send pv get-list))
  (define-values (lx ly) (where lst))
  (define detail (findf (lambda (c) (is-a? c text-block-control%)) (send pv panel-controls)))
  (define-values (dx dy) (where detail))
  (define title (car (send pv panel-controls)))
  (define-values (tx ty) (where title))
  (define open (findf (lambda (c) (and (is-a? c button-control%) (equal? (send c get-label) "Open"))) (send pv panel-controls)))
  (define-values (ox oy) (where open))
  (define dominants
    (for*/list ([a (in-list appearances)] [s (in-list scales)])
      (with-appearance a
        (lambda ()
          (define bm (render-panel pv #:scale s))
          (define (hex role) (token-hex role a))
          (define what (format "~a ~ax" a s))
          (write-tour-png! (format "panel-chrome-~a-~ax" a s) bm)
          (check-equal? (dominant-color bm) (hex 'surface) (format "~a: the ground is the paper" what))
          ;; the selected row (the second, below the header): the selection fill and the accent marker
          (define sel-y (+ ly 1 (list-row-height) 4 (list-row-height) (quotient (list-row-height) 2)))
          (check-equal? (bitmap-pixel-hex bm (+ lx 1) sel-y) (hex 'accent) (format "~a: the accent marker" what))
          (check-equal? (bitmap-pixel-hex bm (+ lx (quotient (send lst get-width) 2)) sel-y) (hex 'selection)
                        (format "~a: the selected row's fill" what))
          (check-true (for/or ([x (in-range (+ lx 10) (+ lx 200))])
                        (not (member (bitmap-pixel-hex bm x sel-y) (list (hex 'selection) (hex 'accent)))))
                      (format "~a: the row's text is drawn over its fill" what))
          ;; the detail's text, in the theme's text color on its paper
          (check-true (for*/or ([x (in-range (+ dx 6) (+ dx 120))] [y (in-range (+ dy 6) (+ dy 22))])
                        (not (equal? (bitmap-pixel-hex bm x y) (hex 'surface))))
                      (format "~a: the detail shows the selected row's text" what))
          ;; the title, and a button's box
          (check-true (for*/or ([x (in-range tx (+ tx 40))] [y (in-range ty (+ ty (send title get-height)))])
                        (not (equal? (bitmap-pixel-hex bm x y) (hex 'surface))))
                      (format "~a: the title is drawn" what))
          (check-true (for/or ([x (in-range ox (+ ox (send open get-width)))])
                        (equal? (bitmap-pixel-hex bm x (+ oy (quotient (send open get-height) 2))) (hex 'stroke)))
                      (format "~a: a button's outline" what))
          (dominant-color bm)))))
  (check-not-equal? (first dominants) (third dominants) "light and dark differ"))

;; ---- #549: Command keys from a panel reach the document's keymap ----------------------------------

(define-runtime-path root "..")
(current-library-collection-paths (cons root (current-library-collection-paths)))
(define-runtime-path kv-example "../docs/examples/key-value-document.rkt")
(define main (make-main-frame))            ; hidden: show is never called
(define (pump [n 3]) (for ([i n]) (sleep/yield 0.01)))
(define kv-ext (load-extension! kv-example))
(define dir (make-temporary-file "panel-chrome-~a" 'directory))

(test-case "a Command key with a character goes to the keymap; Command with an arrow stays in the control"
  (check-false (panel-command-key! (key 'left #:cmd #t)))
  (check-false (panel-command-key! (key #\s)) "no Command: not sent"))

(test-case "#549: Command-S with a provider's rows focused saves, as File > Save does"
  (define p (build-path dir "settings.kv"))
  (display-to-file "b = 2\na = 1\n" p)
  (define b (open-file! p))
  (set-current-buffer! b)
  (pump)
  (define view (main-document-view))
  (check-true (is-a? view panel-view%) "the tab shows the provider's panel")
  (define lst (send view get-list))
  (check-true (is-a? lst panel-list%) "its rows are Rackmac's own table, not a native list")
  (send lst click-row! 0)                          ; a row clicked: the rows have the keyboard
  (send view run-action-named! "Sort by Key")
  (check-true (send b is-modified?))
  (check-eq? (deliver! lst (key #\s #:cmd #t)) 'on-char "the frame and its panels let Command-S through to the rows")
  (pump)
  (check-false (send b is-modified?) "Command-S saved")
  (check-equal? (file->string p) "a = 1\nb = 2\n" "the sorted bytes, as File > Save writes them")
  (check-equal? (send lst row-count) 2 "the rows are still there")
  ;; Up and Down stay the rows' own: they move the selection, nothing is sent on
  (send lst click-row! 0)
  (send lst on-char (key 'down))            ; traversal keys: find-row-test.rkt says why not deliver!
  (check-equal? (send lst get-selection) 1)
  ;; a dialog is modal: a Command key in it never acts on the document behind it
  (send view run-action-named! "Sort by Key")
  (send (current-document) changed!)
  (check-true (send b is-modified?))
  (register-panel! 'chrome-modal #:title "Modal" #:place 'dialog
                   #:view (form-view #:fields (list (panel-field 'n "Name" #:kind 'text #:get (lambda () "x") #:set! void))))
  (define-values (dlg fv) (make-panel-dialog 'chrome-modal))
  (send (send fv control-for 'n) on-char (key #\s #:cmd #t))
  (pump)
  (check-true (send b is-modified?) "Command-S in a dialog's field did not save the document behind it")
  (send fv dispose!)
  (unregister-panel! 'chrome-modal)
  (send (current-document) set-modified #f)
  (kill-buffer! b)
  (pump))

(test-case "a form field keeps its own Command keys"
  (define state (make-hasheq '((name . "Pat"))))
  (register-panel! 'chrome-keys #:title "Keys" #:place 'dialog
                   #:view (form-view #:fields (list (panel-field 'name "Name" #:kind 'text
                                                                 #:get (lambda () (hash-ref state 'name))
                                                                 #:set! (lambda (v) (hash-set! state 'name v))))))
  (define-values (dlg fv) (make-panel-dialog 'chrome-keys))
  (define field (send fv control-for 'name))
  ;; Command-A is the field's: it selects the field's text, and nothing reaches the keymap
  (send field on-char (key #\a #:cmd #t))
  (check-equal? (field-selected-text (send field get-editor-state)) "Pat")
  (send fv dispose!)
  (unregister-panel! 'chrome-keys))

(unload-extension! kv-ext)
(unregister-panel! 'chrome-test)
