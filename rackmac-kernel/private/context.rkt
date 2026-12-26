#lang racket/base
;; What a command is told (docs/KERNEL.md §7.4), and the data that asks for one to be run (§7.7). Making a context is
;; command.rkt's; these are only the structs, so that presentation types can name them.
(provide (struct-out context) (struct-out invocation) (struct-out invocation-template) person-sources sources)

;; caller: who had the command run: 'person, 'kernel or a part's id. addresses: argument name -> address, for the arguments
;; that came from the screen. extend?: Shift was held, so a motion extends the selection. Opaque and sealed, like an origin:
;; else any code could make one.
(struct context (workspace view document subject scope source extend? caller run addresses)
  #:authentic
  #:sealed
  #:property prop:custom-write
  (lambda (c port mode) (fprintf port "#<context: ~a, view ~a>" (context-source c) (context-view c))))

(define person-sources '(key menu palette toolbar context-menu))
(define sources (append person-sources '(script replay follow-up)))

;; arguments: the values given, in order: a value, a `presented`, '#:subject (take it from the subject) or '#:none (absent).
;; by: the owner that asks, whose grants decide whether it may.
(struct invocation (command arguments context key by) #:transparent)
(struct invocation-template (command arguments) #:transparent)
