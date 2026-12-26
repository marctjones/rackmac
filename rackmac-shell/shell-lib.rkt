#lang racket/base
;; `(require rackmac/shell)` in a part: the values the window and a part exchange, and the window work a
;; command of a part does. The shell is the window. A part’s code runs as that part.
(require "entries.rkt" "workspace.rkt" "inside.rkt" "window-work.rkt"
         (only-in "link-layer.rkt" view-round)
         (only-in "look.rkt" text-look-in)
         (only-in "typing.rkt" send-edits!)
         (only-in "completing.rkt" offer-completions!)
         (only-in "menus.rkt" context-menu-for)
         (only-in "at-caret.rkt" [text-of view-text])
         (only-in "commands.rkt" read-only-document? text-edits-type)
         (only-in "date-words.rkt" due-in-numbers today day-in-words)
         (only-in "text-picture.rkt" names-local-picture? picture-in-text-type)
         (only-in "chart-paint.rkt" paint-chart!)
         (only-in "note-links.rkt" wiki-target)
         (only-in "../rackmac-kernel/main.rkt" document-record-ref document-record-source document-record-version
                  document-modified? make-message))
(provide (all-from-out "entries.rkt")
         (all-from-out "window-work.rkt")
         document-record-ref document-record-source document-record-version document-modified?
         read-only-document? text-edits-type
         arrange! view-of view-change with-view mode-change update-view! change-workspace! run-from-window!
         view-state-modes view-state-selection view-record
         shown-signal workspace-signal
         due-in-numbers today day-in-words
         view-round text-view-of
         inside? select-inside! back-outside! hear-outside!
         send-edits! text-look-in offer-completions! context-menu-for
         names-local-picture? picture-in-text-type paint-chart! wiki-target
         make-message message-change)

(define (text-view-of view)
  (with-handlers ([exn:fail? (lambda (_) #f)])
    (view-text view)))
