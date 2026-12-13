#lang racket/base
;; Criterion 3 of docs/TEXT-ENGINE-DESIGN.md §6 (Japanese input through the system input method),
;; as far as it can be checked without typing: shows the spike's view in a window and calls, in
;; this process, the two NSTextInputClient methods an input method calls on the view racket/gui
;; makes for a canvas (mred/private/wx/cocoa/window.rkt): setMarkedText:selectedRange: (the text
;; being composed) and insertText: (the text committed). No keystroke goes through the system, so
;; the input method itself, its candidate window and the keyboard are not exercised: a person
;; typing with the Japanese input method is the real test.
;;
;;   racket tools/text-view-spike/ime-probe.rkt
(require "../../tests/no-front.rkt")
(require racket/class racket/gui/base ffi/unsafe/objc ffi/unsafe
         "view.rkt" "../../rackmac-text/main.rkt")

(define d (make-shared-doc (string->state "契約書: ")))
(define f (new frame% [label "Rackmac text view spike: input method probe"] [width 600] [height 200] [x 60] [y 60]))
(define v (new text-view% [parent f] [doc d] [prose? #f]))
(send f show #t)
(void (send v set-caret! (editor-state-length (shared-doc-state d))))
(let loop ([i 0]) (when (< i 50) (yield) (sleep 0.01) (loop (add1 i))))

(define view (send v get-client-handle))       ; the canvas's NSView
(import-class NSString)
(define-cstruct _NSRange ([location _ulong] [length _ulong]))
(define (ns s) (tell (tell NSString alloc) initWithUTF8String: #:type _string s))

;; composing: the input method shows "にほんご", the caret at its end
(tellv view setMarkedText: (ns "にほんご") selectedRange: #:type _NSRange (make-NSRange 4 0))
(let loop ([i 0]) (when (< i 30) (yield) (sleep 0.01) (loop (add1 i))))
(define marked? (tell #:type _BOOL view hasMarkedText))
(printf "after setMarkedText: hasMarkedText ~a; the document: ~s (composition is not in the document)\n"
        marked? (editor-state-string (shared-doc-state d)))

;; committing: the input method inserts the chosen text
(tellv view insertText: (ns "日本語"))
(let loop ([i 0]) (when (< i 50) (yield) (sleep 0.01) (loop (add1 i))))
(printf "after insertText: hasMarkedText ~a; the document: ~s\n"
        (tell #:type _BOOL view hasMarkedText) (editor-state-string (shared-doc-state d)))
(define ok? (equal? (editor-state-string (shared-doc-state d)) "契約書: 日本語"))
(printf "committed text reached the view as characters: ~a\n" ok?)
(send f show #f)
(exit (if ok? 0 1))
