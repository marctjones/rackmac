#lang racket/base
;; The part of the buffer seam (buffer-api.rkt) that readers low in the module graph need: the
;; Library's Recents, the sidebar and the status bar ask the caret of EVERY tab, and buffer-api.rkt
;; sits above editor.rkt (which reaches those readers), so requiring it from them would be a cycle.
;; buffer-api.rkt re-exports these under its contracts; this module requires nothing above buffer.rkt.
(require racket/class "buffer.rkt" "document.rkt" "document-view.rkt")
(provide text-buffer? buffer-selection-or-false buffer-text buffer-line+column text-model-document)

;; A buffer these functions work on: one whose document is text in the engine (text-model<%>) that
;; claims the `text` capability, which the seam then works on. (Every tab has a document, never itself:
;; wave 3, K.)
(define (text-buffer? b)
  (define d (text-model-document b))
  (and d (document-supports? d 'text) #t))

;; The document of tab b when it is text in the engine (document.rkt's text-model<%>), else #f.
(define (text-model-document b)
  (define d (and (is-a? b buffer%) (buffer-document b)))
  (and d (is-a? d text-model<%>) d))

;; The selection of ANY tab: (cons start end) when its document is text, #f when a model owns it (a
;; .docx, a CSV grid) or b is not a buffer. Never an error.
(define (buffer-selection-or-false b)
  (define d (text-model-document b))
  (and d (send d text-selection)))

;; The text of ANY tab, or of its part from start to end: what its document holds (the engine's state,
;; or a model's text: a .docx with every change accepted, a CSV grid's file text). The readers of a tab's
;; words (word count, a panel reading an open file, Compare, export) read this.
(define (buffer-text b [start 0] [end 'eof])
  (send (buffer-document b) document-text start end))

;; The line (from 1) and column (from 1) of position pos in ANY tab; a tab a model owns reads as its
;; document's text.
(define (buffer-line+column b pos)
  (cond
    [(text-model-document b)
     => (lambda (d)
          (define line (send d text-position->line pos))
          (values line (add1 (- pos (send d text-line-start line)))))]
    [else
     (define before (buffer-text b 0 pos))
     (define m (regexp-match-positions* #rx"\n" before))
     (values (add1 (length m)) (add1 (- pos (if (null? m) 0 (cdr (car (reverse m)))))))]))
