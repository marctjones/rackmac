#lang racket/base
;; Slides that are written as a Markdown note (rackmac-parts/slides/note-slides.rkt), in the window: beside the text, in a show, as a PowerPoint file and as a PDF.
(require "isolated.rkt" "part-code.rkt" "support.rkt" rackunit racket/file racket/list
         (only-in "../../rally/rally/main.rkt" signal-peek window-root)
         (only-in "../../rally/rally/draw.rkt" fill-rect! picture-pixels render-picture write-picture)
         (only-in "../../rally/rally/editor.rkt" selection-single sel-range-head selection-main)
         (only-in "../../rally/rally/element.rkt" element-children element-data element-type element-type-name property root-element root-focused)
         (only-in "../../rally/rally/test.rkt" click! find headless-kept-awake headless-window-key! window-run-frame!)
         "../../rackmac-kernel/main.rkt" "../files.rkt" "../full-screen.rkt" (only-in "../printing.rkt") (only-in "../note-decks.rkt" deck-edit) "../window.rkt" "../workspace.rkt"
         (only-in "../../rackmac-pptx/main.rkt" open-presentation presentation-count))

(start-shell!)
(part-names 'slides "shown.rkt" shown-slides? shown-slides-count shown-slide-title shown-slide-steps shown-slide-missing)
(part-names 'slides "talk.rkt" running-show show-at)
(define shell (open-shell!))
(turns)

(define (all-of name [w shell])
  (let look ([el (root-element (window-root w))])
    (append (if (eq? (element-type-name (element-type el)) name) (list el) '()) (append-map look (element-children el)))))
(define (large) (let ([found (all-of 'slide-canvas)]) (and (pair? found) (car found))))
(define (at) (property (large) 'index))
(define (shown) (property (large) 'shown))
(define (caret view) (sel-range-head (selection-main (view-state-selection (view-of (current-workspace) view)))))
(define (place-of view words) (caar (regexp-match-positions (regexp-quote words) (text-in view))))
(define (go-to! view words) (update-view! view #:selection (selection-single (place-of view words) (place-of view words))) (turns))
(define (faults) (for/list ([r (in-list (recent-reports 50))] #:unless (eq? (report-level r) 'slow)) (list (report-subject r) (report-message r))))

(void (put! "green.png" (write-picture (render-picture 400 200 (lambda (g) (fill-rect! g "#00ff00" 0 0 400 200))))))
(define note
  (string-append "---\nslides: true\n---\n\n## Plan\n\n> - One\n> - Two\n\n::: notes\nSay hello\n:::\n\n## Picture\n\n![A field](green.png)\n\n![Gone](gone.png)\n\n## Thanks\n\nThat is all.\n"))
(define view (open-file! (put! "talk.md" note)))

(test-case "a note that is a deck shows its slides beside the text, and the text has the keyboard"
  (until "the slides" large)
  (turns)
  (check-equal? (shown-slides-count (shown)) 3)
  (check-equal? (length (all-of 'text-view)) 2)       ; the other one is to type in on the slide, and does not show yet
  (check-false (eq? (root-focused (window-root shell)) (large)))
  (check-equal? (shown-slide-missing (shown) 1) '("A picture is not shown: gone.png"))
  (check-equal? (faults) '()))

(test-case "the slide that shows is the one with the caret, and the buttons move the caret"
  (go-to! view "Thanks")
  (until "the last slide" (lambda () (= (at) 2)))
  (void (click! (find shell #:role 'button #:name "Previous Slide")))
  (until "the slide before" (lambda () (= (at) 1)))
  (check-equal? (caret view) (place-of view "## Picture"))
  (until "its picture"
         (lambda () (window-run-frame! shell) (let ([kept (hash-ref (element-data (large)) 'kept #f)]) (and kept (vector-ref kept 2)))))
  (define-values (w h pixels) (picture-pixels (vector-ref (hash-ref (element-data (large)) 'kept) 1)))
  (check-true (for*/or ([y (in-range (quotient h 4) h 4)]) (let ([i (* 4 (+ (quotient w 2) (* w y)))]) (equal? (list (bytes-ref pixels i) (bytes-ref pixels (+ i 1)) (bytes-ref pixels (+ i 2))) '(0 255 0))))))

(test-case "typing changes the slides"
  (define end (string-length (text-in view)))
  (type! view "\n## More\n\nWords\n" end)
  (until "a fourth slide" (lambda () (= (shown-slides-count (shown)) 4)))
  (check-equal? (shown-slide-title (shown) 3) "More")
  (check-equal? (faults) '()))

(test-case "a show goes through what comes item by item, and back to all of it"
  (go-to! view "Plan")
  (until "the first slide" (lambda () (= (at) 0)))
  (check-equal? (shown-slide-steps (shown) 0) 2)
  (check-equal? (run! view 'start-slide-show) 'done)
  (until "the show" running-show)
  (define its (running-show))
  (define w (first (full-screen-windows (first (full-screens)))))
  (define (step) (property (car (all-of 'slide-canvas w)) 'step))
  (define (place) (signal-peek (show-at its)))
  (define (comes-to its) (until (format "slide and step ~a" its) (lambda () (equal? (list (place) (step)) its))))
  (comes-to '(0 0))
  (check-equal? (headless-kept-awake) '(("Showing slides" display)) "the display does not go dark during a talk")
  (headless-window-key! w 'right)
  (comes-to '(0 1))
  (headless-window-key! w 'right)
  (headless-window-key! w 'right)
  (comes-to '(1 0))
  (until "the caret to go along" (lambda () (= (caret view) (place-of view "## Picture"))))
  (headless-window-key! w 'left)
  (comes-to '(0 2))
  (headless-window-key! w 'escape)
  (until "the show to be over" (lambda () (not (running-show))))
  (check-equal? (headless-kept-awake) '())
  (check-equal? (faults) '()))

(define (written name) (let ([path (file name)]) (until name (lambda () (file-exists? path))) (file->bytes path)))
(test-case "the slides as a PowerPoint file, and as a PDF"
  (choosing (file "talk.pptx") (void (run! view 'export-as-powerpoint)) (turns))
  (check-equal? (presentation-count (open-presentation (written "talk.pptx"))) 4)
  (until "the message" (lambda () (for/or ([m (messages)]) (regexp-match? #rx"talk.pptx.* is written.*gone.png" m))))
  (choosing (file "talk.pdf") (void (run! view 'export-slides-as-pdf)) (turns))
  (define pdf (written "talk.pdf"))
  (check-regexp-match #rx#"^%PDF" pdf)
  (until "the message" (lambda () (for/or ([m (messages)]) (regexp-match? #rx"talk.pdf.*4 slides" m)))))

(test-case "a presentation is exported as a PDF by the usual command"
  (define its (open-file! (file "talk.pptx")))
  (until "its slides" (lambda () (pair? (all-of 'slide-thumb))))
  (choosing (file "deck.pdf") (void (run! its 'export-as-pdf)) (turns))
  (check-regexp-match #rx#"^%PDF" (written "deck.pdf"))
  (show-view! view)
  (until "the note again" (lambda () (and (large) (null? (all-of 'slide-thumb))))))

(test-case "the slides are hidden and shown again, and a show starts without them"
  (check-equal? (run! view 'show-note-slides) 'done)
  (until "the text alone" (lambda () (not (large))))
  (go-to! view "Thanks")
  (check-equal? (run! view 'start-slide-show-here) 'done)
  (until "the show" running-show)
  (check-equal? (signal-peek (show-at (running-show))) 2)
  (headless-window-key! (first (full-screen-windows (first (full-screens)))) 'escape)
  (until "the show to be over" (lambda () (not (running-show))))
  (check-equal? (run! view 'show-note-slides) 'done)
  (until "the slides" large))

(test-case "a note becomes slides, in one step that Undo takes back"
  (define plain (open-file! (put! "plain.md" "# One\n\nWords\n\n# Two\n\nMore\n")))
  (turns 30)
  (check-false (large))
  (check-equal? (run! plain 'note-to-slides) 'done)
  (check-equal? (text-in plain) "---\nslides: true\n---\n\n# One\n\nWords\n\n# Two\n\nMore\n")
  (until "its slides" large)
  (check-equal? (shown-slides-count (shown)) 2)
  (void (run! plain 'undo))
  (check-equal? (text-in plain) "# One\n\nWords\n\n# Two\n\nMore\n")
  (until "the text alone" (lambda () (not (large)))))

(test-case "what makes a text a deck"
  (check-equal? (deck-edit "---\nmarp: true\n---\n# A\n") #f)
  (check-equal? (deck-edit "---\ntitle: A\n---\nx") '(13 13 "slides: true\n"))
  (check-equal? (deck-edit "---\n---\nx") '(4 4 "slides: true\n"))
  (check-equal? (deck-edit "---\nslides: false\n---\nx") '(4 17 "slides: true"))
  (check-equal? (deck-edit "a\r\nb") '(0 0 "---\r\nslides: true\r\n---\r\n\r\n")))
(check-equal? (faults) '())
