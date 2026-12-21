#lang racket/base
;; tools/window-render.rkt draws the whole main window, never shown, into a PNG: the before and after
;; images of a layout change. The image is the window's size at the display's scale.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/math racket/file racket/class racket/draw racket/runtime-path "../tools/window-render.rkt")

(define-runtime-path letter "../rackmac-docx/tests/corpus/textutil-letter.docx")
(define-runtime-path contract "../rackmac-docx/tests/corpus/pandoc-contract.docx")
(define-runtime-path redline "../rackmac-docx/tests/corpus/pandoc-redline.docx")

(test-case "a .docx window drawn to a PNG of the window's size"
  (define out (make-temporary-file "rackmac-window~a.png"))
  (render-window! letter out #:width 900 #:height 600)
  (define bs (file->bytes out))
  (check-equal? (subbytes bs 1 4) #"PNG")
  (define (u32 i) (integer-bytes->integer bs #f #t i (+ i 4)))
  (define scale (/ (u32 16) 900))
  (check-not-false (memv scale '(1 2)) "the window's width, at 1x or 2x: the toolbar did not widen it")
  (delete-file out))

(test-case "Dark Mode: a .docx page stays white paper on a dark desk (R5)"
  (define out (make-temporary-file "rackmac-window~a.png"))
  (render-window! contract out #:theme 'dark #:width 1280 #:height 820)
  (define bm (read-bitmap out))
  (define w (send bm get-width))
  (define h (send bm get-height))
  (define (rgb x y)
    (define c (make-object color%))
    (send (new bitmap-dc% [bitmap bm]) get-pixel (exact-round x) (exact-round y) c)
    (list (send c red) (send c green) (send c blue)))
  ;; the document area is the window's whole width (the Library's sidebar is on Rally now, #782, #833): the page is
  ;; centred, so its middle is paper and the area near the window's left edge is desk
  (define mid (rgb (* w 0.5) (* h 0.8)))
  (check-true (andmap (lambda (v) (> v 245)) mid) (format "paper is white: ~a" mid))
  (define desk (rgb (* w 0.08) (* h 0.8)))
  (check-true (andmap (lambda (v) (< v 80)) desk) (format "desk is dark: ~a" desk))
  (delete-file out))

(test-case "the banner and the Comments panel fit the window: neither widens it"
  (define out (make-temporary-file "rackmac-window~a.png"))
  (render-window! redline out #:width 1100 #:height 760 #:panel 'toggle-comments)   ; the default window
  (define bs (file->bytes out))
  (define w (integer-bytes->integer bs #f #t 16 20))
  (check-not-false (memv (/ w 1100) '(1 2)) (format "~a px for a 1,100 pt window" w))
  (delete-file out))
