#lang racket/base
;; A panel that is only a title, a place and values: choosing, Copy, Find, and the command that opens a value of its type (#894).
;; Off screen, on Rally's headless host, with a clipboard in memory.
(require "isolated.rkt" rackunit racket/file racket/list
         (only-in "../../rally/rally/main.rkt" action? action-id current-clipboard dock-layout dock-tabs list-view-rows list-view? memory-clipboard
                  request-clipboard screens signal-peek)
         (only-in "../../rally/rally/element.rkt" element-descendants root-focus!)
         (only-in "../../rally/rally/test.rkt" headless-frame! headless-key! headless-root make-headless run-host-step!)
         (only-in "../../rally/rally/element.rkt" rows-count)
         "../../rackmac-kernel/main.rkt" "../menus.rkt" "../panel.rkt" "../panels.rkt" "../start.rkt" "../workspace.rkt")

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

(test-case "a panel goes to its side of the layout, and leaves it"
  (define documents (dock-layout (dock-tabs '(1 2))))
  (define with (call-service 'panels 'place 'fruits 'right documents))
  (check-true (panel-in-front? with 'fruits))
  (check-false (panel-in-front? (take-panel-away 'fruits with) 'fruits)))
