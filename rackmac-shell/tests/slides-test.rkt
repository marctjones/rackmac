#lang racket/base
;; PowerPoint files as the person has them (rackmac-parts/slides): what is drawn, and going through the slides, Find and Copy in the window. The files
;; are made here.
(require "isolated.rkt" "support.rkt" rackunit racket/file racket/list racket/string
         (only-in "../../rally/main.rkt" document-save! document-set-close! signal-peek window-closed? window-root)
         (only-in "../../rally/draw.rkt" [rect-x bounds-x] [rect-y bounds-y] [rect-w bounds-w] [rect-h bounds-h] fill-rect! picture-pixels render-picture write-picture)
         (only-in "../../rally/element.rkt" element-absolute-bounds element-children element-data element-type element-type-name property root-element root-focused)
         (only-in "../../rally/host/window.rkt" window-run-frame!)
         (only-in "../../rally/test.rkt" click! drag! find find-all headless-close-box! headless-control headless-window-key! headless-window-type! root-pointer!)
         (only-in "../../rackmac-pptx/tests/build.rkt" bar-chart box deck-file rect-form relations shape sheet solid words)
         (only-in "../../rally/rally-platform/rally/platform/files.rkt" current-files-backend)
         "../../rackmac-kernel/main.rkt" (only-in "../../rackmac-kernel/presentation.rkt" present-text)
         "../files.rkt" "../photo.rkt" "../slides.rkt" "../slide-paint.rkt" (except-in "../slide-show.rkt" start-slide-show!) "../window.rkt" "../workspace.rkt" (only-in "../slide-view.rkt" shown-slide-movables slide-view-fit) (only-in "../../rackmac-pptx/main.rkt" movable-box movable-place open-presentation read-presentation)
         (only-in "../../rackmac-kernel/part/kernel.rkt" kind-value-data) (only-in "../../rackmac-slides/main.rkt" deck-slides frame-attrs frame-content frame-kind rect-h rect-w rect-x rect-y slide-attrs slide-frames slide-title slides-view-deck)
         (only-in "../../rackmac-flow/main.rkt" cell-attrs flow-doc-blocks row-cells table-rows))

;; ---- what is drawn ----------------------------------------------------------------------------------

(define (sld . shapes) (sheet "sld" (string-append* shapes)))
(define (drawn file #:picture [picture #f] #:find [find #f])     ; a pixel for each point
  (define s (first (deck-slides (slides-view-deck (read-presentation (open-presentation file))))))
  (define-values (_w _h pixels) (picture-pixels (render-picture 960 540 (lambda (g) (paint-slide! g s 960 540 #:find find #:picture-of (lambda (_name _wide) picture))))))
  pixels)
(define (color-at pixels x y) (for/list ([i 3]) (bytes-ref pixels (+ i (* 4 (+ x (* 960 y)))))))
;; Whether something is drawn there that is not white.
(define (ink? p x y w h) (for*/or ([i (in-range x (+ x w) 2)] [j (in-range y (+ y h))]) (not (equal? (color-at p i j) '(255 255 255)))))

(test-case "shapes, the master's too, are where the file says"
  (define p (drawn (deck-file (list (sld (shape #:look (string-append (box 100 100 200 100) (rect-form "rect") (solid "FF0000")))
                                         (shape #:look (string-append (box 400 100 100 100) (rect-form "ellipse") (solid "0000FF"))))))))
  (check-equal? (color-at p 200 150) '(255 0 0))
  (check-equal? (color-at p 95 150) '(255 255 255))
  (check-equal? (color-at p 450 150) '(0 0 255))
  (check-equal? (color-at p 403 103) '(255 255 255) "outside the circle")
  (check-equal? (color-at p 480 535) '(17 34 51) "the master's stripe"))

(test-case "words are drawn, where their anchor says, and those sought are marked"
  (define file (deck-file (list (sld (shape #:look (box 100 100 300 200) #:body "<a:bodyPr anchor=\"b\"/><a:p><a:r><a:rPr sz=\"2400\"/><a:t>Budget</a:t></a:r></a:p>")))))
  (define p (drawn file))
  (check-true (ink? p 105 260 100 38))
  (check-false (ink? p 105 105 100 100))
  (define found (drawn file #:find (lambda (text) (regexp-match-positions* #rx"udg" text))))
  (check-true (for*/or ([x (in-range 105 200)] [y (in-range 260 298)]) (equal? (color-at found x y) '(255 224 102)))))

(test-case "a picture without its left half"
  (define two (render-picture 100 50 (lambda (g) (fill-rect! g "#ff0000" 0 0 50 50) (fill-rect! g "#00ff00" 50 0 50 50))))
  (define file
    (deck-file (list (sld (string-append "<p:pic><p:nvPicPr><p:cNvPr id=\"5\" name=\"P\"/><p:nvPr/></p:nvPicPr><p:blipFill><a:blip r:embed=\"p\"/><a:srcRect l=\"50000\"/></p:blipFill><p:spPr>"
                                         (box 100 100 200 200) "</p:spPr></p:pic>")))
               #:rels '(("p" "image" "../media/a.png")) #:more (list (cons "ppt/media/a.png" (write-picture two)))))
  (check-equal? (color-at (drawn file #:picture two) 110 200) '(0 255 0)))

(test-case "a chart is drawn in its place"
  (define file
    (deck-file (list (sld (string-append "<p:graphicFrame><p:nvGraphicFramePr/><p:xfrm><a:off x=\"1270000\" y=\"1270000\"/><a:ext cx=\"5080000\" cy=\"3810000\"/></p:xfrm><a:graphic>"
                                         "<a:graphicData uri=\"http://schemas.openxmlformats.org/drawingml/2006/chart\"><c:chart xmlns:c=\"http://schemas.openxmlformats.org/drawingml/2006/chart\" r:id=\"c\"/>"
                                         "</a:graphicData></a:graphic></p:graphicFrame>")))
               #:rels '(("c" "chart" "../charts/chart1.xml")) #:more (list (cons "ppt/charts/chart1.xml" bar-chart))))
  (define p (drawn file))
  (define (red-in? x y w h) (for*/or ([i (in-range x (+ x w) 5)] [j (in-range y (+ y h) 5)]) (equal? (color-at p i j) '(255 0 0))))
  (check-true (red-in? 300 100 200 300) "the taller column, at the right")
  (check-false (red-in? 100 100 200 100) "nothing above the lower one")
  (check-false (red-in? 520 100 200 300) "nothing outside"))

(test-case "how a camera says that a photo is to be turned"
  ;; a JPEG's beginning with one segment, and in that one a table with one entry: tag 274, a short, once, its value
  (define (photo big? turn)
    (define (n v size) (integer->integer-bytes* v size big?))
    (define exif (bytes-append #"Exif\0\0" (if big? #"MM" #"II") (n 42 2) (n 8 4) (n 1 2) (n 274 2) (n 3 2) (n 1 4) (n turn 2) #"\0\0" #"\0\0\0\0"))
    (bytes-append #"\377\330\377\341" (integer->integer-bytes* (+ 2 (bytes-length exif)) 2 #t) exif #"\377\332\0\2"))
  (define (integer->integer-bytes* v size big?) (integer->integer-bytes v size #f big?))
  (check-equal? (jpeg-turn (photo #t 6)) 6)
  (check-equal? (jpeg-turn (photo #f 8)) 8)
  (check-equal? (jpeg-turn (photo #f 99)) 1)
  (check-equal? (map jpeg-turn (list #"" #"\377\330\377\332" #"\211PNG" (subbytes (photo #t 6) 0 20))) '(1 1 1 1))
  (check-equal? (picture-upright #"\211PNG") #"\211PNG"))

;; ---- in the window ----------------------------------------------------------------------------------

(start-shell!)

;; Asked before anything else, and nothing is opened to find out.
(define seen #f)
(define-command (which-system) #:title "Which" #:help "Says what stands for the system." (set! seen (current-files-backend)))
(void (run! (new-file!) 'which-system))
(unless (and seen (eq? seen (current-files-backend))) (error "a command would reach the real system: see isolated.rkt"))
(close-all!)

(define shell (open-shell!))
(turns)
(define mod (if (eq? (system-type) 'macosx) '(meta) '(control)))
(define picture (write-picture (render-picture 600 400 (lambda (g) (fill-rect! g "#00ff00" 0 0 600 400)))))
(define (titled s) (shape #:ph "type=\"title\"" #:body (words s)))
(define talk
  (deck-file (list (sld (shape #:ph "type=\"title\"" #:look (box 100 200 760 140) #:body (words "Plan"))) (sld (titled "Budget") "<p:pic><p:nvPicPr><p:nvPr/></p:nvPicPr><p:blipFill><a:blip r:embed=\"p\"/></p:blipFill><p:spPr>" (box 300 200 300 200) "</p:spPr></p:pic>")
                   (sld (titled "Thanks") (shape #:look (box 300 200 360 140) #:body "<a:bodyPr/><a:p><a:fld id=\"{1}\" type=\"datetime1\"><a:t>1 May</a:t></a:fld></a:p>")))
             #:rels '(("p" "image" "../media/a.png") ("n" "notesSlide" "../notesSlides/n1.xml"))
             #:more (list (cons "ppt/media/a.png" picture) (cons "ppt/notesSlides/n1.xml" (sheet "notes" (shape #:ph "type=\"body\" idx=\"1\"" #:body (words "Say hello")))))))

(define (all-of name [w shell])
  (let look ([el (root-element (window-root w))])
    (append (if (eq? (element-type-name (element-type el)) name) (list el) '()) (append-map look (element-children el)))))
(define (large) (let ([found (all-of 'slide-canvas)]) (and (pair? found) (car found))))
(define (at) (property (large) 'index))
(define (record view) (view-record (current-workspace) view))
;; What failed. That something took long is said too, and depends on what else the computer does.
(define refusal #rx"fills in itself|not a picture that")      ; which the tests here ask for
(define (faults)
  (for/list ([r (in-list (recent-reports 50))] #:unless (or (eq? (report-level r) 'slow) (regexp-match? refusal (report-message r)))) (list (report-level r) (report-subject r) (report-message r))))

(define view (open-file! (put! "talk.pptx" talk)))
(test-case "the file opens as slides, with small ones beside, and the keys go through them"
  (until "the slides to show" large)
  (until "the keyboard to be with them" (lambda () (eq? (root-focused (window-root shell)) (large))))
  (turns)
  (check-equal? (length (all-of 'slide-thumb)) 3)
  (check-equal? (at) 0)
  (headless-window-key! shell 'right)
  (until "the second slide" (lambda () (= (at) 1)))
  (headless-window-key! shell 'end)
  (until "the last slide" (lambda () (= (at) 2)))
  (headless-window-key! shell 'right)
  (turns)
  (check-equal? (at) 2)
  (headless-window-key! shell 'home)
  (until "the first slide" (lambda () (= (at) 0))))

(test-case "Find goes to the slide with the words, and on from the last to the first"
  (headless-window-key! shell #\f #:mods mod)
  (until "the field" (lambda () (not (eq? (root-focused (window-root shell)) (large)))))
  (headless-window-type! shell "budget")
  (until "the slide with it" (lambda () (= (at) 1)))
  (check-equal? (property (large) 'find) "budget")
  (headless-window-key! shell 'escape)
  (until "the slides to have the keyboard again" (lambda () (eq? (root-focused (window-root shell)) (large))))
  (check-equal? (property (large) 'find) ""))

;; The second slide, which shows now, has a picture, decoded in the background: the slide is drawn again when it has come.
(test-case "a picture on a slide shows once it is there"
  (until "the slide with all of its pictures"
         (lambda () (window-run-frame! shell) (let ([kept (hash-ref (element-data (large)) 'kept #f)]) (and kept (vector-ref kept 2)))))
  (define-values (w h pixels) (picture-pixels (vector-ref (hash-ref (element-data (large)) 'kept) 1)))
  (define at (* 4 (+ (quotient (* w 450) 960) (* w (quotient (* h 300) 540)))))
  (check-equal? (for/list ([i 3]) (bytes-ref pixels (+ at i))) '(0 255 0)))

;; ---- the slide show -----------------------------------------------------------------------------------

;; The headless host has one display. slide-steps-test.rkt has which display gets what; here the notes are opened on the same one.
(define (shows name w) (property (car (all-of 'slide-canvas w)) name))
(define (fills-display? w) (and (for/or ([h (in-list ((headless-control) 'windows))]) (eqv? ((headless-control) 'fullscreen h) 0)) (not (window-closed? w))))
(define (one-pixel w el-name x y)       ; what the element there draws last, by its own picture of the slide
  (define-values (wide _h pixels) (picture-pixels (vector-ref (hash-ref (element-data (car (all-of el-name w))) 'kept) 1)))
  (for/list ([i 3]) (bytes-ref pixels (+ i (* 4 (+ x (* wide y)))))))

(test-case "the show starts from its key, full screen, and Escape leaves it at the slide it came to"
  (headless-window-key! shell 'home)
  (until "the first slide" (lambda () (= (at) 0)))
  (check-equal? (run! view 'start-slide-show) 'done)
  (until "the show" running-show)
  (define its (running-show))
  (define w (show-slides-window its))
  (check-false (show-notes-window its) "there is one display")
  (check-true (fills-display? w))
  (turns)
  (window-run-frame! w)
  (check-equal? (shows 'ground w) 'black)
  (check-equal? (one-pixel w 'slide-canvas 2 2) '(255 255 255) "the slide is drawn")
  (headless-window-key! w 'right)
  (until "the second slide" (lambda () (eqv? (signal-peek (show-at its)) 1)))
  (check-equal? (shows 'index w) 1)
  (check-equal? (at) 1 "the pane goes along")
  (click! (find w #:role 'image))
  (until "a click to go on" (lambda () (eqv? (signal-peek (show-at its)) 2)))
  (headless-window-key! w #\space)
  (until "the end" (lambda () (eq? (signal-peek (show-at its)) 'end)))
  (check-equal? (shows 'ground w) 'end)
  (window-run-frame! w)
  (headless-window-key! w 'left)
  (until "the last slide again" (lambda () (eqv? (signal-peek (show-at its)) 2)))
  (headless-window-key! w 'escape)
  (until "the show to be over" (lambda () (not (running-show))))
  (check-true (window-closed? w))
  (check-equal? (at) 2)
  (check-false (window-closed? shell)))

(test-case "it starts from the slide that shows, with the key too"
  (until "the slides to have the keyboard" (lambda () (eq? (root-focused (window-root shell)) (large))))
  (headless-window-key! shell 'enter #:mods mod)
  (until "the show" running-show)
  (check-equal? (signal-peek (show-at (running-show))) 2)
  (end-slide-show!)
  (check-false (running-show)))

(test-case "the speaker's window has the slide, the next one and the notes, and the two go and close together"
  (define shown (read-shown-slides (bytes->slide-file talk)))
  (define went '())
  (define its (open-show! shown 0 (lambda (i) (set! went (cons i went))) 0 0))
  (define-values (w notes) (values (show-slides-window its) (show-notes-window its)))
  (turns)
  (window-run-frame! notes)
  (check-equal? (map (lambda (el) (property el 'index)) (all-of 'slide-canvas notes)) '(0 1))
  (check-equal? (length (find-all notes #:name #rx"Say hello")) 1)
  (click! (find notes #:role 'button #:name "Next Slide"))
  (until "the second slide" (lambda () (eqv? (signal-peek (show-at its)) 1)))
  (check-equal? (shows 'index w) 1)
  (check-equal? went '(1))
  (headless-window-key! w 'end)
  (until "the last slide" (lambda () (eqv? (signal-peek (show-at its)) 2)))
  (window-run-frame! notes)
  (check-equal? (length (find-all notes #:name "This is the last slide.")) 1)
  (headless-close-box! notes)
  (until "both to close" (lambda () (and (window-closed? w) (window-closed? notes))))
  (check-false (running-show)))

(test-case "closing the show leaves the small slides of the pane as they were"
  (turns)
  (check-equal? (length (all-of 'slide-thumb)) 3)
  (check-equal? (faults) '()))

(test-case "nothing was changed by looking at it"
  (check-false (unsaved? view))
  (check-equal? (document-record-kind (record view)) 'powerpoint))

;; ---- changes ------------------------------------------------------------------------------------------

(define (slides-now) (property (large) 'shown))
(define (titles) (for/list ([i (in-range (shown-slides-count (slides-now)))]) (shown-slide-title (slides-now) i)))
(define (focused) (root-focused (window-root shell)))
;; As the menu does it: with what is chosen in the pane.
(define (from-menu! name) (run-from-window! view name #:source 'menu #:subject (signal-peek subject-signal)))
(define (applies? name)
  (define ctx (make-context (current-workspace) #:view view #:subject (signal-peek subject-signal)))
  ((command-applies (entry-value (resolve 'command name (context-scope ctx)))) ctx))
(define (now-in-file) (kind-value-data (document-record-value (record view))))
(define (saved-titles) (map slide-title (deck-slides (slides-view-deck (read-presentation (open-presentation (file->bytes (build-path folder "talk.pptx"))))))))
(test-case "a click on a shape opens its words, and what is typed is on the slide, in the document and in the saved file"
  (headless-window-key! shell 'home)
  (until "the first slide" (lambda () (= (at) 0)))
  (window-run-frame! shell)
  (click! (find shell #:role 'image #:name #rx"^Slide 1 of"))       ; its middle, where the title is
  (until "the box to have the keyboard" (lambda () (not (eq? (focused) (large)))))
  (headless-window-type! shell "New ")
  (until "the words on the slide" (lambda () (regexp-match? #rx"New " (shown-slide-title (slides-now) 0))))
  (check-not-false (focused) "the keyboard stays")
  (check-false (eq? (focused) (large)))
  (headless-window-type! shell "and ")
  (until "more words" (lambda () (regexp-match? #rx"New and " (first (titles)))))
  (check-true (unsaved? view))
  (headless-window-key! shell 'escape)
  (until "the slide to have the keyboard" (lambda () (eq? (focused) (large))))
  (document-save! (file-of view))
  (check-equal? (saved-titles) (titles))
  (check-false (unsaved? view))
  (check-equal? (faults) '()))

(test-case "Undo takes the words back"
  (check-equal? (run! view 'undo) 'done)
  (check-equal? (run! view 'undo) 'done)
  (check-true (until "the words of before" (lambda () (equal? (titles) '("Plan" "Budget" "Thanks"))))))

(test-case "a slide is copied, moved and deleted, and the pane goes along"
  (define (do! name) (check-equal? (run! view name (slide-selection (slides-now) (at))) 'done))
  (do! 'slide-duplicate)
  (until "the copy" (lambda () (equal? (titles) '("Plan" "Plan" "Budget" "Thanks"))))
  (check-equal? (at) 1 "the copy shows")
  (until "its small one" (lambda () (window-run-frame! shell) (= (length (all-of 'slide-thumb)) 4)))
  (do! 'slide-move-down)
  (until "the move" (lambda () (equal? (titles) '("Plan" "Budget" "Plan" "Thanks"))))
  (check-equal? (at) 2 "the slide that shows is still that one")
  (do! 'slide-delete)
  (until "it to be gone" (lambda () (equal? (titles) '("Plan" "Budget" "Thanks"))))
  (check-equal? (at) 2)
  (check-equal? (run! view 'undo) 'done)
  (until "it to be back" (lambda () (= (length (titles)) 4)))
  (check-equal? (at) 2 "and to show")
  (for ([_ 2]) (check-equal? (run! view 'undo) 'done))
  (until "the slides of before" (lambda () (equal? (titles) '("Plan" "Budget" "Thanks"))))
  (check-equal? (faults) '()))

(test-case "a new slide comes after the one that shows, from its button, its key or a layout that is picked, and its title is typed"
  (headless-window-key! shell 'home)
  (until "the first slide" (lambda () (= (at) 0)))
  (window-run-frame! shell)
  (click! (find shell #:role 'button #:name "New Slide"))
  (until "the new slide" (lambda () (equal? (titles) '("Plan" "" "Budget" "Thanks"))))
  (check-equal? (at) 1 "it shows")
  (window-run-frame! shell)
  (define title (for/first ([f (in-list (slide-frames (second (deck-slides (slides-view-deck (read-presentation (now-in-file)))))))] #:when (hash-ref (frame-attrs f) 'hint #f)) f))
  (check-equal? (hash-ref (frame-attrs title) 'hint) "Click to add a title")
  (check-equal? (run! view 'slide-words (shown-slide-name (slides-now) 1) (string-join (map number->string (hash-ref (frame-attrs title) 'place)) " ") "" "Next") 'done)
  (until "its title" (lambda () (equal? (titles) '("Plan" "Next" "Budget" "Thanks"))))
  (headless-window-key! shell #\n #:mods (append mod '(alt)))
  (until "one more" (lambda () (equal? (titles) '("Plan" "Next" "" "Budget" "Thanks"))))
  (check-equal? (run-from-window! view 'slide-new-with-layout #:source 'menu #:subject (signal-peek subject-signal)) 'asking)
  (until "the layouts" (lambda () (window-run-frame! shell) (pair? (find-all shell #:role 'list-box-option))))
  (check-equal? (length (find-all shell #:role 'list-box-option #:name "Layout")) 1 "by its name")
  (turns)
  (click! (find shell #:role 'list-box-option))
  (until "a third" (lambda () (equal? (titles) '("Plan" "Next" "" "" "Budget" "Thanks"))))
  (check-equal? (at) 3)
  (window-run-frame! shell)
  (click! (find shell #:role 'list-item #:name #rx"^6 "))
  (headless-window-key! shell 'enter)
  (until "a last one" (lambda () (equal? (titles) '("Plan" "Next" "" "" "Budget" "Thanks" ""))))
  (for ([_ 5]) (check-equal? (run! view 'undo) 'done))
  (until "the slides of before" (lambda () (equal? (titles) '("Plan" "Budget" "Thanks"))))
  (check-equal? (faults) '()))

(test-case "a presentation without slides says so and has the button; one without layouts says why there can be none"
  (define (without-slides p) (if (zero? (slide-file-count p)) p (without-slides (slide-file-without p (first (slide-file-names p))))))
  (define none (without-slides (bytes->slide-file talk)))
  (define other (open-file! (put! "none.pptx" (slide-file->bytes none))))
  (until "the words" (lambda () (window-run-frame! shell) (pair? (find-all shell #:name "This presentation has no slides."))))
  (turns)
  (window-run-frame! shell)
  (click! (find shell #:role 'button #:name "New Slide"))
  (until "the slide" (lambda () (and (large) (= (shown-slides-count (slides-now)) 1))))
  (check-equal? (run! other 'undo) 'done)
  (check-regexp-match #rx"no layouts" (slide-file-with-added (empty-slide-file) #f #f))
  (check-equal? (slide-file-count (slide-file-with-added (bytes->slide-file talk) "ppt/slides/gone.xml" #f)) 4 "after one that is not there: at the end")
  (check-equal? (faults) '())
  (document-set-close! files other)
  (turns))

;; ---- things on a slide --------------------------------------------------------------------------------

;; The mouse at points of the slide that shows: pressed at the first, let go at the last.
(define (mouse! . points)
  (window-run-frame! shell)
  (define b (element-absolute-bounds (large)))
  (define-values (left top fit) (slide-view-fit (large) (bounds-w b) (bounds-h b)))
  (define (send! type p) (root-pointer! (window-root shell) type (+ (bounds-x b) left (* fit (car p))) (+ (bounds-y b) top (* fit (cdr p)))))
  (send! 'pointer-move (first points))
  (send! 'pointer-down (first points))
  (for ([p (in-list (rest points))]) (send! 'pointer-move p))
  (send! 'pointer-up (last points)))
(define (object i) (list-ref (hash-ref (slide-attrs (second (deck-slides (slides-view-deck (read-presentation (now-in-file)))))) 'movables) i))
(define (box-is? i x y w h) (let ([b (movable-box (object i))]) (for/and ([a (list (rect-x b) (rect-y b) (rect-w b) (rect-h b))] [b (list x y w h)]) (< (abs (- a b)) 1.5))))
(define (to-slide! key name) (headless-window-key! shell key) (until name (lambda () (= (at) (case key [(home) 0] [else 2])))))

;; Until what shows is what is in the document.
(define (settled) (until "the slide to be read" (lambda () (equal? (shown-text-boxes) (map (lambda (m) (movable-box m)) (hash-ref (slide-attrs (second (deck-slides (slides-view-deck (read-presentation (now-in-file)))))) 'movables))))))
(define (shown-text-boxes) (map movable-box (shown-slide-movables (slides-now) 1)))

(define other-picture (write-picture (render-picture 400 100 (lambda (g) (fill-rect! g "#0000ff" 0 0 400 100)))))
(test-case "a picture is clicked, and another one is put in its place"
  (click! (find shell #:role 'list-item #:name #rx"^2 "))
  (until "the second slide" (lambda () (= (at) 1)))
  (check-false (applies? 'slide-replace-picture))
  (mouse! '(450 . 300))
  (check-true (pair? (slide-view-chosen (large))))
  (check-true (applies? 'slide-replace-picture))
  (define path (put! "other.png" other-picture))
  (choosing path (check-equal? (from-menu! 'slide-replace-picture) 'asking) (until "the new picture" (lambda () (box-is? 1 300 262.5 300 75))))
  (check-equal? (run! view 'undo) 'done)
  (until "the old one" (lambda () (box-is? 1 300 200 300 200)))
  (choosing (put! "no.png" "hello") (from-menu! 'slide-replace-picture) (until "to be told" (lambda () (ormap (lambda (m) (regexp-match? #rx"not a picture" m)) (messages)))))
  (check-true (box-is? 1 300 200 300 200)))

(test-case "it is dragged to another place, made larger at a corner, and moved with the arrows"
  (settled)
  (check-equal? (slide-view-chosen (large)) (movable-place (object 1)))
  (mouse! '(450 . 300) '(460 . 300) '(550 . 350))
  (until "the drag" (lambda () (box-is? 1 400 250 300 200)))
  (settled)
  (mouse! '(700 . 450) '(710 . 455) '(730 . 470))
  (until "the corner" (lambda () (box-is? 1 400 250 330 220)))
  (settled)
  (for ([_ 3]) (headless-window-key! shell 'left))
  (until "the arrows" (lambda () (box-is? 1 382 250 330 220)))
  (settled)
  (check-equal? (at) 1 "and not to another slide")
  (headless-window-key! shell 'escape)
  (turns)
  (check-false (slide-view-chosen (large)))
  (for ([_ 3]) (check-equal? (run! view 'undo) 'done))
  (until "where it was" (lambda () (box-is? 1 300 200 300 200)))
  (settled)
  (mouse! '(450 . 300) '(451 . 301))
  (check-true (box-is? 1 300 200 300 200) "a click is no drag")
  (headless-window-key! shell 'escape)
  (check-equal? (faults) '()))

(define table-deck
  (deck-file (list (sld (titled "Numbers")
                        (string-append "<p:graphicFrame><p:nvGraphicFramePr/><p:xfrm><a:off x=\"1270000\" y=\"2540000\"/><a:ext cx=\"5080000\" cy=\"1270000\"/></p:xfrm><a:graphic><a:graphicData uri=\"http://schemas.openxmlformats.org/drawingml/2006/table\"><a:tbl><a:tblPr/>"
                                       "<a:tblGrid><a:gridCol w=\"2540000\"/><a:gridCol w=\"2540000\"/></a:tblGrid><a:tr h=\"1270000\">"
                                       (string-append* (for/list ([w '("North" "South")]) (format "<a:tc><a:txBody>~a</a:txBody><a:tcPr/></a:tc>" (words w)))) "</a:tr></a:tbl></a:graphicData></a:graphic></p:graphicFrame>")))))
(test-case "words are typed in a table's cell, and Tab goes on to the next one"
  (define its (open-file! (put! "table.pptx" table-deck)))
  (define (cells) (for*/list ([f (slide-frames (first (deck-slides (slides-view-deck (read-presentation (kind-value-data (document-record-value (record its))))))))] #:when (eq? (frame-kind f) 'table)
                              [r (table-rows (first (flow-doc-blocks (frame-content f))))] [c (row-cells r)]) (hash-ref (cell-attrs c) 'words)))
  (until "the slide" (lambda () (and (large) (equal? (shown-slide-title (slides-now) 0) "Numbers"))))
  (turns)
  (mouse! '(150 . 230))
  (until "the box" (lambda () (not (eq? (focused) (large)))))
  (headless-window-key! shell 'end)
  (headless-window-type! shell " side")
  (headless-window-key! shell 'tab)
  (headless-window-key! shell 'home)
  (headless-window-type! shell "The ")
  (headless-window-key! shell 'escape)
  (until "both cells" (lambda () (equal? (cells) '("North side" "The South"))))
  (check-equal? (faults) '())
  (answering "Don\u2019t Save" (document-set-close! files its))
  (turns))

(define (all-one-reading?) (for/and ([t (in-list (all-of 'slide-thumb))]) (eq? (property t 'shown) (slides-now))))
(test-case "from the words on the slide to the notes, each keeps what was typed and the notes keep the keyboard"
  (headless-window-key! shell 'home)
  (until "the first slide" (lambda () (= (at) 0)))
  (window-run-frame! shell)
  (click! (find shell #:role 'image #:name #rx"^Slide 1 of"))
  (until "the box" (lambda () (not (eq? (focused) (large)))))
  (headless-window-type! shell "One ")
  (click! (find shell #:name "Notes" #:role 'text-input))
  (define notes (focused))
  (headless-window-type! shell "Two ")
  (until "both" (lambda () (and (regexp-match? #rx"One " (first (titles))) (regexp-match? #rx"Two " (shown-slide-notes-words (slides-now) 0)))))
  (check-eq? (focused) notes)
  (check-equal? (at) 0)
  (window-run-frame! shell)
  (check-true (all-one-reading?) "the small slides are the new ones")
  (for ([_ 2]) (check-equal? (run! view 'undo) 'done))
  (until "the words of before" (lambda () (equal? (first (titles)) "Plan")))
  (check-equal? (faults) '()))

(test-case "a change that cannot be made is told, and the words are put back"
  (click! (find shell #:role 'image #:name #rx"^Slide 1 of"))
  (headless-window-key! shell 'escape)
  (until "the slide to have the keyboard" (lambda () (eq? (focused) (large))))
  (headless-window-key! shell 'end)
  (until "the last slide" (lambda () (= (at) 2)))
  (define version (document-record-version (record view)))
  (window-run-frame! shell)
  (click! (find shell #:role 'image #:name #rx"^Slide 3 of"))
  (until "the box" (lambda () (not (eq? (focused) (large)))))
  (headless-window-key! shell 'home)
  (headless-window-key! shell 'right)
  (headless-window-type! shell "x")
  (until "to be told" (lambda () (ormap (lambda (m) (regexp-match? refusal m)) (messages))))
  (headless-window-key! shell 'escape)
  (until "the box to close" (lambda () (eq? (focused) (large))))
  (check-equal? (document-record-version (record view)) version)
  (check-regexp-match #rx"1 May" (shown-slide-text (slides-now) 2)))

(test-case "a small slide is dragged to another place, and Delete takes out the one that shows"
  (window-run-frame! shell)
  (drag! (find shell #:role 'list-item #:name #rx"^1 ") (find shell #:role 'list-item #:name #rx"^3 "))
  (until "the first to be further down" (lambda () (not (equal? (first (titles)) "Plan"))))
  (check-equal? (run! view 'undo) 'done)
  (until "the order of before" (lambda () (equal? (titles) '("Plan" "Budget" "Thanks"))))
  (window-run-frame! shell)
  (click! (find shell #:role 'list-item #:name #rx"^2 "))
  (until "the second slide" (lambda () (= (at) 1)))
  (headless-window-key! shell 'delete)
  (until "it to be gone" (lambda () (equal? (titles) '("Plan" "Thanks"))))
  (check-equal? (run! view 'undo) 'done)
  (until "it to be back" (lambda () (equal? (titles) '("Plan" "Budget" "Thanks"))))
  (click! (find shell #:role 'image #:name #rx"^Slide 2 of"))
  (check-equal? (faults) '()))

(test-case "notes are typed below the slide"
  (headless-window-key! shell 'home)
  (until "the first slide" (lambda () (= (at) 0)))
  (click! (find shell #:name "Notes" #:role 'text-input))
  (headless-window-type! shell "Oh. ")
  (until "the notes" (lambda () (regexp-match? #rx"Oh[.] " (shown-slide-notes-words (slides-now) 0))))
  (document-save! (file-of view))
  (check-equal? (shown-slide-notes-words (read-shown-slides (bytes->slide-file (file->bytes (build-path folder "talk.pptx")))) 0) (shown-slide-notes-words (slides-now) 0))
  (check-equal? (faults) '()))

(test-case "a file that is no presentation is refused in words, and nothing was reported"
  (answering "OK" (check-false (open-file! (put! "wrong.pptx" "hello"))))
  (check-true (pair? asked))
  (check-regexp-match #rx"not a PowerPoint file" (bytes->slide-file #"hello"))
  (check-equal? (faults) '())
  (close-all!))

(test-case "what the library says of slides"
  (define shown (read-shown-slides (bytes->slide-file talk)))
  (check-true (shown-slides? shown))
  (check-equal? (shown-slides-count shown) 3)
  (check-equal? (shown-slide-title shown 1) "Budget")
  (check-equal? (shown-slide-notes shown 1) "Say hello")
  (check-equal? (present-text (slide-selection shown 1)) "Budget")
  (check-equal? (shown-slides-search shown "PLAN" #:from 1) 0)
  (check-false (shown-slides-search shown "PLAN" #:from 1 #:case? #t))
  (check-equal? (shown-slides-search shown "a" #:from 1 #:back? #t) 1)
  (check-false (shown-slides-search shown "" #:from 0)))
