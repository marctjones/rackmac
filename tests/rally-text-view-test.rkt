#lang racket/base
;; The text engine's view in a Rally element (view-rally.rkt), headless: typing, clicking, an input
;; method's text and the caret's rectangle reach the view, the view draws into Rally's frame, and
;; none of it loads racket/gui (Rackmac on Rally, rally#20's proof of concept).
(require rackunit racket/class
         "../rackmac/text-engine/view-core.rkt" "../rackmac/text-engine/view-rally.rkt"
         "../rally/host/headless.rkt" (only-in "../rally/root.rkt" root-focus! root-text-input! root-caret-rect)
         (only-in "../rally/geom.rkt" rect?)
         (only-in "../rackmac/text-lib.rkt" editor-state-text text->string))

(define (text-of v) (text->string (editor-state-text (shared-doc-state (send v get-doc)))))

(define (fresh [s "hello"])
  (define doc (make-shared-doc (string->state s)))
  (define v (new text-view-rally% [doc doc] [buffered? #f] [blit? #f]))
  (define el (text-view-element v))
  (define hl (make-headless el #:width 300 #:height 200))
  (root-focus! (headless-root hl) el)
  (values v el hl))

(test-case "keys type into the document and move the caret"
  (define-values (v el hl) (fresh "hello"))
  (send v set-caret! 5)
  (headless-key! hl #\!)
  (check-equal? (text-of v) "hello!")
  (headless-key! hl 'left)
  (headless-key! hl 'backspace)
  (check-equal? (text-of v) "hell!")
  (headless-key! hl 'enter)
  (check-equal? (text-of v) "hell\n!"))

(test-case "a click places the caret"
  (define-values (v el hl) (fresh "hello world"))
  (send v set-caret! 11)
  (headless-click! hl 1 1)
  (check-equal? (send v get-caret) (send v position-at 1 1)))

(test-case "an input method composes inline, then commits"
  (define-values (v el hl) (fresh ""))
  (root-text-input! (headless-root hl) 'compose "にほ" #:start 2)
  (check-equal? (send v get-composition) "にほ")
  (check-equal? (text-of v) "")
  (headless-frame! hl)
  (check-pred rect? (root-caret-rect (headless-root hl)))
  (root-text-input! (headless-root hl) 'commit "日本")
  (check-equal? (send v get-composition) "")
  (check-equal? (text-of v) "日本"))

(test-case "the view draws into Rally's frame"
  (define-values (v el hl) (fresh "hello"))
  (send v clear-paint-times!)
  (headless-key! hl #\x)
  (headless-frame! hl)
  (check-true (pair? (send v paint-times))))

(test-case "nothing here loads racket/gui"
  (check-false (module-declared? 'racket/gui/base #f)))
