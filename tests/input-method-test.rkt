#lang racket/base
;; Input methods drawn inline (rackmac/ui/input-method.rkt, docs/TEXT-ENGINE-DESIGN.md §6 criterion 3):
;; the pure parts (UTF-16 ranges, the text shown with a composition in it), and how the text field and
;; the engine's view draw a composition they are told of, without it entering their text, and drop it
;; on a click or when the focus leaves. The input method itself is not driven here: on macOS its
;; calls reach the view through input-method-cocoa.rkt, which a person typing Japanese checks
;; (tools/text-view-spike/ime-probe.rkt calls setMarkedText: and insertText: directly).
(require "no-front.rkt")
(require "isolated-home.rkt")
(require rackunit racket/class racket/gui/base
         "../rally/host/gui/input-method.rkt"
         "../rackmac/ui/controls/main.rkt"
         "../rackmac/text-engine/view.rkt"
         "../rackmac-text/main.rkt")

(define (pixels bm)
  (define w (send bm get-width)) (define h (send bm get-height))
  (define b (make-bytes (* 4 w h)))
  (send bm get-argb-pixels 0 0 w h b)
  b)

(test-case "UTF-16 offsets map to characters"
  (check-equal? (utf16-length "にほんご") 4)
  (check-equal? (utf16-length "a😀b") 4)                 ; the emoji is two units
  (check-equal? (utf16->index "a😀b" 3) 2)
  (check-equal? (utf16->index "a😀b" 1) 1)
  (check-equal? (utf16->index "abc" 99) 3))

(test-case "compose-into puts the composition in place of the selection"
  (define-values (shown c0 c1 caret) (compose-into "契約書: X" 5 6 "にほんご" 2))
  (check-equal? shown "契約書: にほんご")
  (check-equal? (list c0 c1 caret) '(5 9 7)))

(test-case "attaching answers whether the platform composes inline"
  (define f (new frame% [label "ime"] [width 300] [height 100]))
  (define tf (new text-field-control% [parent f]))
  (check-equal? (input-method-attached? tf) (eq? (system-type 'os) 'macosx)))

(test-case "the text field draws a composition but does not hold it"
  (define f (new frame% [label "ime"] [width 300] [height 100]))
  (define tf (new text-field-control% [parent f] [init-value "契約書: "]))
  (define st (cstate #f #f #t #t))
  (define (draw)
    (define bm (make-bitmap 260 30))
    (send tf draw-control (send bm make-dc) 260 30 st)
    (pixels bm))
  (define before (draw))
  (send tf composition-changed! "にほんご" 0 2)
  (check-equal? (send tf get-composition) "にほんご")
  (check-equal? (send tf get-value) "契約書: ")
  (check-not-equal? (draw) before)
  ;; committed text arrives as characters, as typing does
  (send tf composition-changed! "" 0 0)
  (check-equal? (draw) before)
  (for ([c (in-string "日本語")]) (send tf on-char (new key-event% [key-code c])))
  (check-equal? (send tf get-value) "契約書: 日本語"))

(test-case "the text field drops a composition when the focus leaves or on a click"
  (define f (new frame% [label "ime"] [width 300] [height 100]))
  (define tf (new text-field-control% [parent f]))
  (send tf composition-changed! "かな" 0 0)
  (send tf on-focus #f)
  (check-equal? (send tf get-composition) "")
  (send tf composition-changed! "かな" 0 0)
  (send tf on-event (new mouse-event% [event-type 'left-down] [x 10] [y 10] [left-down #t]))
  (check-equal? (send tf get-composition) "")
  (check-equal? (send tf get-value) ""))

(test-case "the engine's view draws a composition at the caret, not in the document"
  (define hidden (new frame% [label "ime"]))
  (define d (make-shared-doc (string->state "契約書: ")))
  (define v (new text-view% [parent hidden] [doc d] [prose? #f] [fixed-size (cons 400 120)]))
  (void (send v set-caret! (editor-state-length (shared-doc-state d))))
  (define before (pixels (send v render-frame 400 120 1.0)))
  (send v composition-changed! "にほんご" 1 2)
  (define during (pixels (send v render-frame 400 120 1.0)))
  (check-not-equal? during before)
  (check-equal? (editor-state-string (shared-doc-state d)) "契約書: ")
  ;; the same frame drawn whole matches the one drawn from the last (the composition is in the row's spec)
  (send v invalidate!)
  (check-equal? (pixels (send v render-frame 400 120 1.0)) during)
  (send v composition-changed! "" 0 0)
  (check-equal? (pixels (send v render-frame 400 120 1.0)) before)
  (send v composition-changed! "かな" 0 0)
  (send v on-focus #f)
  (check-equal? (send v get-composition) ""))
