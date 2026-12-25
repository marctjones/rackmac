#lang racket/base
;; The side panels in the window, without one on the screen (rackmac #974): showing one puts the keyboard in it, what a click and a right click do,
;; a long one, another part that draws them all, and the outline of the note in front.
(require "isolated.rkt" "support.rkt" rackunit racket/list
         (only-in "../../rally/rally/main.rkt" action? action-id dock-panes request-clipboard signal-peek window-content)
         (only-in "../../rally/rally/editor.rkt" sel-range-head selection-cursor selection-main text-view?)
         (only-in "../../rally/rally/element.rkt" element-ancestors element-descendants element-root-of property)
         (only-in "../../rally/rally/test.rkt" accessibility-node-states click! find find-all handle-element handle-node press! root-focused)
         "../../rackmac-kernel/main.rkt" "../files.rkt" "../panel.rkt" "../settings.rkt" "../window.rkt" "../workspace.rkt")

(start-shell!)
(define shell (open-shell!))
(turns)
(define mod (if (eq? (system-type) 'macosx) 'meta 'control))

(define-presentation-type test-fruit #:contract string? #:noun "fruit" #:default 'eat-fruit #:examples '("Apple") #:doc "A fruit.")
(define eaten '())
(define-command (eat-fruit [fruit test-fruit-type #:from-subject]) #:title "Eat" #:help "Eats the fruit." (set! eaten (cons fruit eaten)))
(void (register! 'panel 'fruits (panel "Fruits" 'right (lambda (_) '("Apple" "Banana" "Cherry" "Damson")) #:type 'test-fruit)))

(define (toggle! name) (run-from-window! (active-view (current-workspace)) 'show-panel name) (turns))
(define (panes) (dock-panes (shown-layout (current-workspace))))
(define (focused) (root-focused (element-root-of (window-content shell))))
(define (rows-element name) (handle-element (find shell #:role 'list #:name name)))
(define (row name) (find shell #:name name #:role 'list-item))
(define (chosen) (map presented-value (subject-selection (signal-peek subject-signal))))
(define (copied) (define got #f) (request-clipboard '(text) (lambda (_ text) (set! got text))) got)
(define (press . keys) (press! shell (if (null? (rest keys)) (first keys) keys)) (turns))

(test-case "a panel that is shown has the keyboard; hidden, the note has it, and Copy is the note's again"
  (void (open-file! (put! "note.txt" "text")))
  (until "the note to have the keyboard" (lambda () (text-view? (focused))))
  (toggle! 'fruits)
  (check-true (and (memq (rows-element "Fruits") (cons (focused) (element-ancestors (focused)))) #t))
  (press 'home)
  (check-equal? (chosen) '("Apple"))
  (press mod #\c)   ; the host without a screen has a clipboard of its own
  (check-equal? (copied) "Apple")
  (press mod #\f)   ; the key that finds in a text finds in the panel here
  (check-true (pair? (find-all shell #:role 'text-input #:name "Find in Fruits")))
  (press 'escape)
  (check-equal? (find-all shell #:role 'text-input #:name "Find in Fruits") '())
  (toggle! 'fruits)
  (check-false (memq 'fruits (panes)))
  (check-true (text-view? (focused)))
  (check-equal? (chosen) '())
  (close-all!))

(test-case "a click chooses a row, Shift several, and Mod adds and takes away one"
  (toggle! 'fruits)
  (click! (row "Banana"))
  (check-equal? (chosen) '("Banana"))
  (click! (row "Damson") #:mods '(shift))
  (check-equal? (chosen) '("Banana" "Cherry" "Damson"))
  (click! (row "Cherry") #:mods (list mod))
  (check-equal? (chosen) '("Banana" "Damson"))
  (click! (row "Apple") #:mods (list mod))
  (check-equal? (chosen) '("Apple" "Banana" "Damson"))
  (check-equal? eaten '() "choosing opens nothing")
  (define menu ((for/or ([el (in-list (cons (rows-element "Fruits") (element-ancestors (rows-element "Fruits"))))]) (property el 'context-menu))))
  (check-true (and (memq 'copy (map action-id (filter action? menu))) #t))
  (click! (row "Cherry"))
  (check-equal? (action-id (first ((for/or ([el (in-list (element-ancestors (rows-element "Fruits")))]) (property el 'context-menu))))) 'eat-fruit
                "the command that opens one is first")
  (toggle! 'fruits))

(test-case "a panel of ten thousand rows makes elements only for those in view"
  (define (size-with n)
    (define entry (register! 'panel 'many (panel "Many" 'right (lambda (_) (for/list ([i (in-range n)]) (format "row ~a" i))))))
    (toggle! 'many)
    (until "the rows" (lambda () (pair? (find-all shell #:name "row 0"))))
    (begin0 (length (element-descendants (window-content shell)))
            (toggle! 'many)
            (unregister! entry)
            (turns)))
  (define few (size-with 200))
  (check-true (<= (size-with 10000) (+ few 5)) (format "~a elements for 200 rows" few)))

(test-case "another part draws every panel, and Rackmac's own is back when it fails"
  (void (open-file! (put! "drawn.md" "# One\n")))
  (define names '((folders "Notes") (outline "Outline") (activity "Activity Log")))
  (for ([n names]) (unless (memq (first n) (panes)) (toggle! (first n))))
  (with-provider 'panels 'other-panels
    '(#:place (lambda (name where layout) (dock-insert layout name (or (dock-first-group layout 'center) '(center))))
      #:view (lambda (request) (described-view (panel-request-title request) (lambda () (text/data (string-append "Drawn: " (panel-request-title request)))))))
    #:needs '((view elements)) #:before '((require rackmac/elements rackmac/shell rackmac/views))
    (lambda ()
      (for ([n names])
        (run-from-window! #f 'show-panel (first n))   ; one tab may be behind another
        (unless (panel-in-front? (shown-layout (current-workspace)) (first n)) (toggle! (first n)))
        (until (format "~a to be drawn" (second n)) (lambda () (pair? (find-all shell #:name (string-append "Drawn: " (second n)))))))))
  (turns)
  (with-provider 'panels 'broken-panels
    '(#:place (lambda (name where layout) layout) #:view (lambda (request) (error "it draws nothing")))
    #:before '((require rackmac/shell))
    (lambda ()
      (toggle! 'fruits)
      (unless (memq 'fruits (panes)) (toggle! 'fruits))
      (until "Rackmac's own" (lambda () (pair? (find-all shell #:name "Banana"))))))
  (for ([name (in-list (filter symbol? (panes)))])
    (when (panel-in-front? (shown-layout (current-workspace)) name) (toggle! name)))
  (close-all!))

(test-case "the outline follows the note in front and what is typed; a heading chosen has the caret, and the one it is under is marked"
  (define one (open-file! (put! "one.md" "# First\n\ntext\n\n## Second\n\nmore\n")))
  (define (caret view) (sel-range-head (selection-main (view-state-selection (view-of (current-workspace) view)))))
  (define (listed? . names) (andmap (lambda (n) (pair? (find-all shell #:name n))) names))
  (define (marked? name) (and (memq 'selected (accessibility-node-states (handle-node (find shell #:name name)))) #t))
  (toggle! 'outline)
  (until "the headings" (lambda () (listed? "First" "Second")))
  (click! (find shell #:name "Second"))
  (until "the caret to go there" (lambda () (= (caret one) 15)))
  (update-view! one #:selection (selection-cursor 9))
  (until "the first to be marked" (lambda () (marked? "First")))
  (check-equal? (run! one 'edit-text '((2 7 "Opening"))) 'done)
  (until "the new words" (lambda () (listed? "Opening" "Second")))
  (void (open-file! (put! "two.md" "# Other\n")))
  (until "the other note's" (lambda () (and (listed? "Other") (null? (find-all shell #:name "Second")))))
  (close-all!))
