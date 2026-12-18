#lang racket/base
;; Commands that ask for what they need (ARGS, docs/COMMAND-ARGS-DESIGN.md): argument specs, filling
;; them from values, answers or the palette's own field, cancel, recording and replay.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require rackunit racket/class racket/gui/base
         "../rackmac/ui/controls/main.rkt")

;; ---- the palette's field takes a new label for each argument (§5) ----------------------------------

(test-case "a text field's label can change: the text stays and typing goes on"
  (define f (new frame% [label "args"] [width 400] [height 100]))
  (define t (new text-field-control% [parent f] [label "Command"] [init-value "go"]))
  (send f reflow-container)
  (send t set-label "Line:")
  (check-equal? (send t get-label) "Line:")
  (check-equal? (send t get-value) "go" "the text is kept")
  (send t set-value "")
  (send t on-char (new key-event% [key-code #\1]))
  (check-equal? (send t get-value) "1"))
