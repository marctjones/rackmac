#lang racket/base
;; PowerPoint files as the person has them (rackmac-parts/slides): what is drawn, and going through the slides, Find and Copy in the window. The files
;; are made here.
(require "isolated.rkt" "support.rkt" rackunit racket/list racket/string
         (only-in "../../rally/main.rkt" signal-peek window-root)
         (only-in "../../rally/draw.rkt" fill-rect! picture-pixels render-picture write-picture)
         (only-in "../../rally/element.rkt" element-children element-data element-type element-type-name property root-element root-focused)
         (only-in "../../rally/host/window.rkt" window-run-frame!)
         (only-in "../../rally/test.rkt" headless-window-key! headless-window-type!)
         (only-in "../../rackmac-pptx/tests/build.rkt" box deck-file rect-form relations shape sheet solid words)
         (only-in "../../rally/rally-platform/rally/platform/files.rkt" current-files-backend)
         "../../rackmac-kernel/main.rkt" (only-in "../../rackmac-kernel/presentation.rkt" present-text)
         "../files.rkt" "../slides.rkt" "../slide-paint.rkt" "../window.rkt" "../workspace.rkt" (only-in "../../rackmac-pptx/main.rkt" open-presentation read-presentation)
         (only-in "../../rackmac-slides/main.rkt" deck-slides slides-view-deck))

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
  (deck-file (list (sld (titled "Plan")) (sld (titled "Budget") "<p:pic><p:nvPicPr><p:nvPr/></p:nvPicPr><p:blipFill><a:blip r:embed=\"p\"/></p:blipFill><p:spPr>" (box 300 200 300 200) "</p:spPr></p:pic>")
                   (sld (titled "Thanks")))
             #:rels '(("p" "image" "../media/a.png") ("n" "notesSlide" "../notesSlides/n1.xml"))
             #:more (list (cons "ppt/media/a.png" picture) (cons "ppt/notesSlides/n1.xml" (sheet "notes" (shape #:ph "type=\"body\" idx=\"1\"" #:body (words "Say hello")))))))

(define (all-of name)
  (let look ([el (root-element (window-root shell))])
    (append (if (eq? (element-type-name (element-type el)) name) (list el) '()) (append-map look (element-children el)))))
(define (large) (let ([found (all-of 'slide-canvas)]) (and (pair? found) (car found))))
(define (at) (property (large) 'index))
(define (record view) (view-record (current-workspace) view))
(define (faults) (remove-duplicates (map report-message (recent-reports 50))))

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

(test-case "nothing in it can be changed, and it is as it was"
  (check-false (unsaved? view))
  (check-equal? (document-record-kind (record view)) 'powerpoint))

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
