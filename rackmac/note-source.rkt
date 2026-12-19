#lang racket/base
;; Pure (no GUI). Where the notes a command can ask for come from (command.rkt's `ask-note`): the
;; palette lists every registered source's notes when it asks (ui/palette.rkt). The Library joins
;; with its index (library/index.rkt); with no source registered the list is empty and the palette
;; says there are no notes. A source is a thunk returning a list of paths and titles, (cons path
;; title); one registered while an extension loads goes when it unloads (owner.rkt).
(require "owner.rkt")
(provide register-note-source! note-source-notes)

(define sources '())

(define (register-note-source! thunk)
  (set! sources (append sources (list thunk)))
  (register-undo! 'note-source (lambda () (set! sources (remq thunk sources)))))

;; Every source's notes, in the order the sources registered.
(define (note-source-notes)
  (apply append (for/list ([s (in-list sources)]) (s))))
