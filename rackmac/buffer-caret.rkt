#lang racket/base
;; The part of the buffer seam (buffer-api.rkt) that readers low in the module graph need: the
;; Library's Recents, the sidebar and the status bar ask the caret of EVERY tab, and buffer-api.rkt
;; sits above editor.rkt (which reaches those readers), so requiring it from them would be a cycle.
;; buffer-api.rkt re-exports these under its contracts; this module requires nothing above buffer.rkt.
(require racket/class "buffer.rkt" "document.rkt" "document-view.rkt")
(provide text-buffer? buffer-selection-or-false)

;; A buffer these functions work on: a buffer whose document is its own text.
(define (text-buffer? b)
  (and (is-a? b buffer%) (eq? (buffer-document b) b) (document-supports? b 'text)))

;; The selection of ANY tab: (cons start end) when its document is text, #f when a model owns it (a
;; .docx, a CSV grid) or b is not a buffer. Never an error.
(define (buffer-selection-or-false b)
  (and (text-buffer? b)
       (cons (send b get-start-position) (send b get-end-position))))
