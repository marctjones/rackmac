#lang racket/base
;; tools/window-render.rkt draws the whole main window, never shown, into a PNG: the before and after
;; images of a layout change. The image is the window's size at the display's scale.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/file racket/runtime-path "../tools/window-render.rkt")

(define-runtime-path letter "../rackmac-docx/tests/corpus/textutil-letter.docx")

(test-case "a .docx window drawn to a PNG of the window's size"
  (define out (make-temporary-file "rackmac-window~a.png"))
  (render-window! letter out #:width 900 #:height 600)
  (define bs (file->bytes out))
  (check-equal? (subbytes bs 1 4) #"PNG")
  (define (u32 i) (integer-bytes->integer bs #f #t i (+ i 4)))
  (define scale (/ (u32 16) 900))
  (check-not-false (memv scale '(1 2)) "the window's width, at 1x or 2x: the toolbar did not widen it")
  (delete-file out))
