#lang racket/base
;; A panel that is only a title, a place and values: choosing, Copy, Find, and the command that opens a value of its type (#894).
;; Off screen, on Rally's headless host, with a clipboard in memory.
(require "isolated.rkt" rackunit racket/file racket/list
         (only-in "../../rally/rally/main.rkt" action? action-id list-view-row-rect list-view-rows list-view? screens signal signal-peek signal-ref signal-set! text-field-value text-field?)
         (only-in "../../rally/rally/dock.rkt" dock-layout dock-tabs)
         (only-in "../../rally/rally/transfer.rkt" current-clipboard memory-clipboard request-clipboard)
         (only-in "../../rally/rally/element.rkt" element-absolute-bounds element-descendants root-focus! root-focused)
         (only-in "../../rally/rally/test.rkt" headless-frame! headless-key! headless-root make-headless run-host-step!)
         (only-in "../../rally/rally/draw.rkt" rect-w rect-x rect-y)
         (only-in "../../rally/rally/element.rkt" rows-count)
         "../../rackmac-kernel/main.rkt" "../menus.rkt" "../panel.rkt" "../panels.rkt" "../start.rkt" "../workspace.rkt" (only-in "../asker.rkt"))

;; The rows are drawn by a part.
(define home (make-temporary-directory))
(void (screens) (start-parts! #:file (build-path home "kernel.rktd") #:kept-in (build-path home "parts")))

(define-presentation-type test-fruit
  #:contract string? #:noun "fruit" #:default 'eat-fruit #:examples '("Apple") #:doc "A fruit.")
(define eaten '())
(define-command (eat-fruit [fruit test-fruit-type #:from-subject])
  #:title "Eat" #:help "Eats the fruit."
  (set! eaten (cons fruit eaten)))
(void (register! 'panel 'fruits (panel "Fruits" 'right (lambda (_) '("Apple" "Banana" "Cherry")) #:type 'test-fruit)))

(define shortcut (if (eq? (system-type) 'macosx) '(meta) '(control)))
(define (copied) (define got #f) (request-clipboard '(text) (lambda (_ text) (set! got text))) got)
;; The panel off screen with the focus in its rows, and those.
(define (open-fruits)
  (define pane (panel-pane 'fruits #:on-open void))
  (define hl (make-headless pane #:width 240 #:height 300))
  (headless-frame! hl)
  (define rows (findf list-view? (element-descendants pane)))
  (root-focus! (headless-root hl) rows)
  (panel-focused! 'fruits)
  (headless-frame! hl)
  (values hl rows))
(define (chosen) (map presented-value (subject-selection (signal-peek subject-signal))))

(test-case "the keyboard chooses rows, and they are what commands act on"
  (define-values (hl _rows) (open-fruits))
  (headless-key! hl 'home)
  (check-equal? (chosen) '("Apple"))
  (headless-key! hl 'down #:mods '(shift))
  (check-equal? (chosen) '("Apple" "Banana"))
  (headless-key! hl #\a #:mods shortcut)
  (check-equal? (chosen) '("Apple" "Banana" "Cherry"))
  (panel-focused! #f)
  (check-equal? (chosen) '() "a document has the focus"))

(test-case "Copy puts the chosen rows on the clipboard, a line each"
  (define-values (hl _rows) (open-fruits))
  (headless-key! hl 'home)
  (headless-key! hl 'down #:mods '(shift))
  (parameterize ([current-clipboard (memory-clipboard)])
    (define items (value-menu (subject-selection (signal-peek subject-signal)) #:more '()))
    ((findf (lambda (i) (and (action? i) (eq? (action-id i) 'copy))) items))
    (check-equal? (copied) "Apple\nBanana")))

(test-case "Return opens a row with its type's command, which the menu offers first"
  (define-values (hl _rows) (open-fruits))
  (headless-key! hl 'end)
  (check-equal? eaten '() "moving opens nothing")
  (headless-key! hl 'enter)
  (run-host-step! #:timeout 0.1)   ; it is opened at the loop's next turn
  (check-equal? eaten '("Cherry"))
  (check-equal? (action-id (first (value-menu (subject-selection (signal-peek subject-signal)) #:more '()))) 'eat-fruit))

(test-case "Find leaves the rows with the words, and Escape brings the others back"
  (define-values (hl rows) (open-fruits))
  (headless-key! hl #\f #:mods shortcut)
  (for ([c (in-string "an")]) (headless-key! hl c))
  (check-equal? (rows-count (list-view-rows rows)) 1)
  (headless-key! hl 'escape)
  (check-equal? (rows-count (list-view-rows rows)) 3))

;; ---- another name, in the row -------------------------------------------------------------------------

(define trees (signal '("Ash" "Beech" "Cedar")))
(define renamed '())
(define-command (rename-tree [tree test-fruit-type #:from-subject]
                             [name string-type #:prompt "New name" #:default (lambda (ctx) (presented-value (first (subject-selection (context-subject ctx)))))])
  #:title "Rename Tree" #:help "Gives the tree another name."
  (set! renamed (cons (list tree name) renamed)))
(void (register! 'panel 'trees (panel "Trees" 'right (lambda (_) (signal-ref trees)) #:type 'test-fruit #:renames 'rename-tree)))
(define (open-trees)
  (define pane (panel-pane 'trees #:on-open void))
  (define hl (make-headless pane #:width 240 #:height 300))
  (define (turn!) (for ([_ 8]) (run-host-step! #:timeout 0.01) (headless-frame! hl)))
  (headless-frame! hl)
  (define rows (findf list-view? (element-descendants pane)))
  (root-focus! (headless-root hl) rows)
  (panel-focused! 'trees)
  (turn!)
  (values hl rows turn!))

(test-case "F2 lets a new name be typed in the row, which has the old one chosen; Return gives it, Escape does not"
  (define-values (hl rows turn!) (open-trees))
  (define (focused) (root-focused (headless-root hl)))
  (headless-key! hl 'home)
  (headless-key! hl 'down)
  (headless-key! hl 'f2)
  (turn!)
  (define field (focused))
  (check-true (text-field? field))
  (check-equal? (text-field-value field) "Beech")
  (define-values (its all row) (values (element-absolute-bounds field) (element-absolute-bounds rows) (list-view-row-rect rows 1)))
  (check-equal? (list (rect-x its) (rect-y its) (rect-w its)) (list (+ (rect-x all) (rect-x row)) (+ (rect-y all) (rect-y row)) (rect-w row)))
  (for ([c (in-string "Birch")]) (headless-key! hl c))
  (headless-key! hl 'enter)
  (turn!)
  (check-equal? renamed '(("Beech" "Birch")) "what was typed took the place of the old name")
  (check-eq? (focused) rows)
  (headless-key! hl 'f2)
  (turn!)
  (headless-key! hl 'escape)
  (turn!)
  (check-equal? (length renamed) 1)
  (check-eq? (focused) rows))

(test-case "rows that change under it end it, and with several rows chosen F2 does nothing"
  (define-values (hl rows turn!) (open-trees))
  (headless-key! hl 'home)
  (headless-key! hl 'f2)
  (turn!)
  (check-true (text-field? (root-focused (headless-root hl))))
  (signal-set! trees '("Alder" "Ash" "Beech" "Cedar"))
  (turn!)
  (check-eq? (root-focused (headless-root hl)) rows)
  (check-equal? (length renamed) 1)
  (headless-key! hl 'down #:mods '(shift))
  (headless-key! hl 'f2)
  (turn!)
  (check-eq? (root-focused (headless-root hl)) rows))

(test-case "a panel goes to its side of the layout, and leaves it"
  (define documents (dock-layout (dock-tabs '(1 2))))
  (define with (call-service 'panels 'place 'fruits 'right documents))
  (check-true (panel-in-front? with 'fruits))
  (check-false (panel-in-front? (take-panel-away 'fruits with) 'fruits)))
