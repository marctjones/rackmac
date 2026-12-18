#lang racket/base
;; Pure (no GUI): a GUI key event as a normalized key (`event->key`). It only `send`s to the event
;; (no GUI import), so synthetic events exercise it in tests, and the text engine's document view can
;; use it without reaching up into the app's input dispatch (input.rkt, which re-exports it). Moved
;; out of input.rkt by SEAMS (docs/PLAN-2026-12-18-BEYOND-EMACS.md).
(require racket/class "keymap.rkt" "platform.rkt")
(provide event->key)

;; On macOS (verified in Racket's Cocoa backend): control-down = Control,
;; meta-down = Command, alt-down = Option. Windows Ctrl maps to control-down.
(define (char-base c)
  (case c
    [(#\return) 'enter] [(#\tab) 'tab] [(#\backspace) 'backspace] [(#\rubout) 'delete]
    [(#\space) (quote space)] [(#\u1B) (quote escape)]
    [else (char-downcase c)]))

(define (symbol-base s)
  (case s
    [(left right up down home end escape insert delete) s]
    [(prior) 'pageup] [(next) 'pagedown] [(numpad-enter) 'enter]
    [(f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20) s]
    [else #f]))       ; 'release, bare modifiers, wheel events, ...: not ours

;; The "other" key codes of a real macOS key event (what the key would have typed without
;; Shift, or without Option) come from gui-lib's keyboard-layout translation
;; (mred/private/wx/cocoa/window.rkt, `alternative`), which shifts the Cocoa modifier flags
;; into Carbon's -- and Command's bit lands on Carbon's Control bit. So with Command held the
;; translation yields the Ctrl characters: a real ⇧⌘Z arrives with other-shift-key-code #\u001A,
;; a real ⌥⌘S (key code ß on a US layout) with other-altgr-key-code #\u0013, ⇧⌘[ with #\u001B
;; (tests/live/, run 2026-10-11; key-translate probed with the control bit). ^A..^Z is the letter,
;; ^[ ^\ ^] ^^ ^_ the key below it, anything else no code. Without Command the codes are the
;; plain characters (Shift+Tab carries #\tab) and pass through unchanged, as do the letters
;; synthetic events carry in tests.
(define (usable-other-code c cmd?)
  (cond [(not (char? c)) #f]
        [(not cmd?) c]
        [(<= 1 (char->integer c) 26) (integer->char (+ 96 (char->integer c)))]
        [(<= 27 (char->integer c) 31) (string-ref "[\\]^_" (- (char->integer c) 27))]
        [(char<? c #\space) #f]
        [else c]))

;; How racket/gui reports modifiers (see the key-event% docs):
;;   macOS:   meta-down = Command, alt-down = Option, control-down = Control.
;;   Windows: meta-down = Alt (alt-down is never set), control-down = Ctrl; AltGr arrives
;;            as Ctrl+Alt with get-control+meta-is-altgr true, and must type, not dispatch.
(define (event->key ev)
  (define code (send ev get-key-code))
  (define shift? (send ev get-shift-down))
  (define ctrl? (send ev get-control-down))
  (define alt? (if (mac?) (send ev get-alt-down) (or (send ev get-meta-down) (send ev get-alt-down))))
  (define cmd? (and (mac?) (send ev get-meta-down)))
  (define altgr? (and (not (mac?)) ctrl? alt? (send ev get-control+meta-is-altgr)))
  (define altgr-code (usable-other-code (send ev get-other-altgr-key-code) cmd?))
  (define shift-code (usable-other-code (send ev get-other-shift-key-code) cmd?))
  (define base
    (cond
      [(char? code)
       (char-base
        (cond [(and alt? (mac?) (char? altgr-code)) altgr-code]    ; Option+a arrives as å
              [(and shift? (char? shift-code)) shift-code]         ; Shift+p arrives as P
              [else code]))]
      [(symbol? code) (symbol-base code)]
      [else #f]))
  (and base
       (not (and altgr? (char? code)))            ; AltGr+q = @ : let the view insert it
       (key base (for/list ([m '(ctrl alt shift cmd)]
                            [down? (list ctrl? alt? shift? cmd?)]
                            #:when down?)
                   m))))
