#lang racket/base
;; Links on slides: found where their words are, and followed from the slide, by the command, and in a slide show. Nothing is opened: the stand-in for the
;; system says what it was asked.
(require "isolated.rkt" "support.rkt" rackunit racket/list
         (only-in "../../rally/rally/main.rkt" signal-peek window-root)
         (only-in "../../rally/rally/element.rkt" element-absolute-bounds element-children element-type element-type-name property root-element shortcut-mod)
         (only-in "../../rally/rally/draw.rkt" rect-h rect-w rect-x rect-y)
         (only-in "../../rally/rally/platform/files.rkt" test-files-calls)
         (only-in "../../rally/rally/test.rkt" root-pointer! window-run-frame!)
         (only-in "../../rackmac-pptx/tests/build.rkt" box deck-file rect-form shape sheet solid)
         "../../rackmac-kernel/main.rkt" "../files.rkt" "../slide-view.rkt" (only-in "../slide-show.rkt" end-slide-show! open-show! show-at show-slides-window) "../window.rkt" "../workspace.rkt")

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
                   (sheet "sld" (shape #:look (box 100 100 400 60) #:body (body "" (plain "The end")))))
             #:rels '(("a" "hyperlink" "https://example.org/report" #t) ("b" "hyperlink" "https://example.org/button" #t))))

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
  (check-false (shown-slide-link-at shown 1 200 115)))

(start-shell!)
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
  (check-equal? (map second (follow!)) '("https://example.org/button")))

(test-case "in a slide show a click on a link follows it, and one beside it goes on"
  (define followed '())
  (define its (open-show! (read-shown-slides (bytes->slide-file file)) 0 void 0 #f #:on-link (lambda (target words) (set! followed (cons (list target words) followed)))))
  (define w (show-slides-window its))
  (turns)
  (click-at! w 200 115 0)
  (check-equal? followed '(("https://example.org/report" "the report")))
  (check-eqv? (signal-peek (show-at its)) 0)
  (click-at! w 480 300 0)
  (check-eqv? (signal-peek (show-at its)) 1)
  (end-slide-show!))
