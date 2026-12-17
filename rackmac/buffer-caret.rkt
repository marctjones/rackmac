#lang racket/base
;; The part of the buffer seam (buffer-api.rkt) that readers low in the module graph need: the
;; Library's Recents, the sidebar and the status bar ask the caret of EVERY tab, and buffer-api.rkt
;; sits above editor.rkt (which reaches those readers), so requiring it from them would be a cycle.
;; buffer-api.rkt re-exports these under its contracts; this module requires nothing above buffer.rkt.
(require racket/class "buffer.rkt" "document.rkt" "document-view.rkt")
(provide text-buffer? buffer-selection-or-false buffer-text buffer-line+column text-model-document)

;; A buffer these functions work on: a buffer whose document is its own text, or text in the new
;; engine (text-model<%>) that claims the `text` capability, which the seam then works on.
(define (text-buffer? b)
  (and (is-a? b buffer%)
       (let ([d (buffer-document b)])
         (and (or (eq? d b) (is-a? d text-model<%>)) (document-supports? d 'text)))))

;; The document of tab b when it is text in the new engine (document.rkt's text-model<%>), else #f.
(define (text-model-document b)
  (define d (and (is-a? b buffer%) (buffer-document b)))
  (and d (is-a? d text-model<%>) d))

;; The selection of ANY tab: (cons start end) when its document is text (a text%, or the new
;; engine's), #f when a model owns it (a .docx, a CSV grid) or b is not a buffer. Never an error.
(define (buffer-selection-or-false b)
  (cond
    [(text-model-document b) => (lambda (d) (send d text-selection))]   ; first: its tab's text% is empty
    [(text-buffer? b) (cons (send b get-start-position) (send b get-end-position))]
    [else #f]))

;; The text of ANY tab, or of its part from start to end: what its document holds, wherever that
;; is (the tab's own text%, the new engine's state, or a model's derived text in the tab). The
;; readers of a tab's words (word count, a panel reading an open file, Compare, export) read this,
;; never the tab's text% directly, which holds nothing when the document is in the new engine, or
;; when a model holds its text itself and keeps no copy in the tab: it says so with the `own-text`
;; capability (the CSV grid since D5b, table-document.rkt). A model that still mirrors its text into
;; the tab (a .docx) is read there, until G5 removes those mirrors.
(define (buffer-text b [start 0] [end 'eof])
  (define d (buffer-document b))
  (if (or (is-a? d text-model<%>) (document-supports? d 'own-text))
      (send d document-text start end)
      (send b document-text start end)))

;; The line (from 1) and column (from 1) of position pos in ANY tab; a tab a model owns reads as
;; its derived text (line 1, column 1 at its start).
(define (buffer-line+column b pos)
  (cond
    [(text-model-document b)
     => (lambda (d)
          (define line (send d text-position->line pos))
          (values line (add1 (- pos (send d text-line-start line)))))]
    [else
     (define para (send b position-paragraph pos))
     (values (add1 para) (add1 (- pos (send b paragraph-start-position para))))]))
