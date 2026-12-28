#lang racket/base
;; Links on slides: found where their words are, and followed from the slide, by the command, and in a slide show. Nothing is opened: the stand-in for the
;; system says what it was asked.
(require "isolated.rkt" "part-code.rkt" "support.rkt" rackunit racket/list
         (only-in "../../rally/rally/main.rkt" focus! signal-peek window-closed? window-root)
         (only-in "../../rally/rally/element.rkt" element-absolute-bounds element-children element-type element-type-name property root-element shortcut-mod)
         (only-in "../../rally/rally/draw.rkt" rect-h rect-w rect-x rect-y)
         (only-in "../../rally/rally/platform/files.rkt" test-files-calls)
         (only-in "../../rally/rally/test.rkt" headless-window-key! root-pointer! window-run-frame!)
         (only-in "../../rackmac-pptx/tests/build.rkt" box deck-file rect-form shape sheet solid)
         "../../rackmac-kernel/main.rkt" (only-in "../../rackmac-kernel/owner.rkt" loaded-owners owner-id) (only-in "../../rackmac-kernel/private/invoker.rkt" unload!)
         "../files.rkt" (only-in "../full-screen.rkt" full-screen-windows full-screens) (only-in "../slides.rkt" bytes->slide-file read-slides) "../window.rkt" "../workspace.rkt")

(start-shell!)
(part-names 'slides "shown.rkt" read->shown shown-slide-link-at shown-slide-link-place)
(part-names 'slides "talk.rkt" end-slide-show! open-show! show-at)
(define (read-shown-slides p) (read->shown (read-slides p)))

(define (linked id text) (format "<a:r><a:rPr sz=\"2400\"><a:hlinkClick r:id=\"~a\"/></a:rPr><a:t>~a</a:t></a:r>" id text))
(define (plain text) (format "<a:r><a:rPr sz=\"2400\"/><a:t>~a</a:t></a:r>" text))
(define no-insets "<a:bodyPr lIns=\"0\" tIns=\"0\" rIns=\"0\" bIns=\"0\"~a/>")
(define (body more . pieces) (format "~a<a:p>~a</a:p>" (format no-insets more) (apply string-append pieces)))
(define button
  (format "<p:sp><p:nvSpPr><p:cNvPr id=\"9\" name=\"Button\"><a:hlinkClick r:id=\"b\"/></p:cNvPr><p:cNvSpPr/><p:nvPr/></p:nvSpPr><p:spPr>~a~a~a</p:spPr></p:sp>" (box 600 400 100 50) (rect-form "rect") (solid "00FF00")))
(define file
  (deck-file (list (sheet "sld" (string-append (shape #:look (box 100 100 400 60) #:body (body "" (plain "See ") (linked "a" "the report") (plain " today")))
                                               (shape #:look (box 700 100 60 300) #:body (body " vert=\"vert\"" (linked "a" "on its side")))
                                               button))
                   (sheet "sld" (string-append (shape #:look (box 100 100 400 60) #:body (body "" (plain "To ") (linked "c\" action=\"ppaction://hlinksldjump" "the first slide")))
                                               (shape #:look (box 100 300 400 60) #:body (body "" (linked "\" action=\"ppaction://hlinkshowjump?jump=previousslide" "go back")))
                                               (shape #:look (box 100 400 400 60) #:body (body "" (linked "d\" action=\"ppaction://hlinksldjump" "a slide that is gone"))))))
             #:rels '(("a" "hyperlink" "https://example.org/report" #t) ("b" "hyperlink" "https://example.org/button" #t) ("c" "slide" "slide1.xml") ("d" "slide" "slide9.xml"))))

(test-case "a link is where its words are, also on their side, or where its shape is"
  (define shown (read-shown-slides (bytes->slide-file file)))
  (define (at x y) (shown-slide-link-at shown 0 x y))
  (check-equal? (at 200 115) '("https://example.org/report" . "the report"))
  (check-false (at 110 115))
  (check-false (at 200 150) "below the line")
  (check-false (at 330 115))
  (check-equal? (at 745 150) '("https://example.org/report" . "on its side"))
  (check-false (at 710 380))
  (check-equal? (at 650 425) '("https://example.org/button" . ""))
  (define (leads x y) (let ([link (shown-slide-link-at shown 1 x y)]) (list (cdr link) (shown-slide-link-place shown 1 (car link)))))
  (check-equal? (leads 200 115) '("the first slide" 0))
  (check-equal? (leads 130 315) '("go back" 0))
  (check-false (shown-slide-link-place shown 0 "https://example.org/report"))
  ;; in files of other programs a slide goes by its number
  (check-equal? (map (lambda (n) (shown-slide-link-place shown 0 (list 'slide n))) '(0 1 2 3)) '(#f 0 1 #f)))

(define shell (open-shell!))
(define (asked-of-system act)
  (define before (length (test-files-calls system)))
  (act)
  (turns)
  (filter (lambda (c) (eq? (car c) 'open-url)) (drop (test-files-calls system) before)))
(define (canvas-in w)
  (let look ([el (root-element (window-root w))])
    (if (eq? (element-type-name (element-type el)) 'slide-canvas) el (ormap look (element-children el)))))
;; A click on a point of the slide. margin: what the view leaves round it.
(define (click-at! w x y margin #:mods [mods '()])
  (window-run-frame! w)
  (define el (canvas-in w))
  (define b (element-absolute-bounds el))
  (define fit (min (/ (- (rect-w b) (* 2 margin)) 960) (/ (- (rect-h b) (* 2 margin)) 540)))
  (define (send! type) (root-pointer! (window-root w) type (+ (rect-x b) (/ (- (rect-w b) (* fit 960)) 2) (* fit x)) (+ (rect-y b) (/ (- (rect-h b) (* fit 540)) 2) (* fit y)) #:mods mods))
  (for-each send! '(pointer-move pointer-down pointer-up)))

(define view (open-file! (put! "links.pptx" file)))
(void (until "the slides" (lambda () (window-run-frame! shell) (canvas-in shell))))

(test-case "on a slide a click chooses, a click with Command or Control follows, and so does the command"
  (check-equal? (map second (asked-of-system (lambda () (click-at! shell 200 115 12 #:mods (list (shortcut-mod)))))) '("https://example.org/report"))
  (check-equal? (asked-of-system (lambda () (click-at! shell 200 115 12))) '())
  (define (follow!) (asked-of-system (lambda () (run-in-focus! view 'slide-open-link #:source 'menu #:subject (signal-peek subject-signal)) (turns 10))))
  (click-at! shell 650 425 12)
  (turns 10)
  (check-equal? (map second (follow!)) '("https://example.org/button"))
  (define (slide) (property (canvas-in shell) 'index))
  (focus! (canvas-in shell) shell)
  (headless-window-key! shell 'escape)
  (headless-window-key! shell 'right)
  (until "the second slide" (lambda () (window-run-frame! shell) (eqv? (slide) 1)))
  (click-at! shell 200 415 12 #:mods (list (shortcut-mod)))
  (until "to be told" (lambda () (for/or ([m (workspace-messages (current-workspace))]) (regexp-match? #rx"does not find" (message-text m)))))
  (click-at! shell 200 115 12 #:mods (list (shortcut-mod)))
  (until "the first slide" (lambda () (window-run-frame! shell) (eqv? (slide) 0))))

(test-case "in a slide show a click on a link follows it, and one beside it goes on"
  (define followed '())
  (define its (open-show! (read-shown-slides (bytes->slide-file file)) 0 void 0 #f #:on-link (lambda (target words) (set! followed (cons (list target words) followed)))))
  (define w (first (full-screen-windows (first (full-screens)))))
  (turns)
  (click-at! w 200 115 0)
  (check-equal? followed '(("https://example.org/report" "the report")))
  (check-eqv? (signal-peek (show-at its)) 0)
  (click-at! w 480 300 0)
  (check-eqv? (signal-peek (show-at its)) 1)
  (click-at! w 200 115 0)
  (check-eqv? (signal-peek (show-at its)) 0)
  (check-equal? (length followed) 1)
  (end-slide-show!))

;; Last, since the slides part is gone after it.
(test-case "the windows of a slide show close when the part that shows it ends"
  (void (open-show! (read-shown-slides (bytes->slide-file file)) 0 void 0 #f))
  (define w (first (full-screen-windows (first (full-screens)))))
  (check-false (window-closed? w))
  (unload! (findf (lambda (o) (eq? (owner-id o) 'slides)) (loaded-owners)))   ; as when another part takes its place
  ;; until they are, what the part drew in them can no longer be laid out, and that is told
  (define end (+ (current-inexact-monotonic-milliseconds) 30000))
  (let loop ()
    (with-handlers ([exn:fail:kernel? void]) (turns 1))
    (unless (or (window-closed? w) (> (current-inexact-monotonic-milliseconds) end)) (loop)))
  (check-true (window-closed? w))
  (check-equal? (full-screens) '()))
