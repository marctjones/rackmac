#lang racket/base
;; Shared plumbing for the Markdown editing commands (#335 md-format-commands, #336
;; md-toolbar-group, #337 md-lists-enter; G3, docs/TEXT-ENGINE-DESIGN.md §8 "Wave G map"): the
;; parsed document for a buffer's CURRENT text, and applying rackmac-markdown/edits.rkt's edits to
;; a buffer as one undo step. Both go through rackmac/api's seam (buffer-api.rkt), so every
;; Markdown command works on a note in the text engine.
;;
;; The document is the root of the tab's Markdown structure (`buffer-structure`). In the engine
;; that is the state's structure field, kept by every transaction, in the Formatted and the
;; Source view alike.
;;
;; This module sits below editor.rkt (md-format.rkt and through it app.rkt require it), and
;; buffer-api.rkt sits above it, so the seam's functions are loaded when first called: by then the
;; app, or the test, has loaded buffer-api.rkt, and this is the same instance.
(require racket/lazy-require "../../../rackmac-markdown/main.rkt")
(lazy-require ["../../buffer-api.rkt" (buffer-structure structure-provider-name structure-root
                                 buffer-substring buffer-length buffer-selection
                                 replace-range! call-with-edit-group)])
(provide current-md-document apply-md-edits! selection-range)

(define (current-md-document b)
  (define st (buffer-structure b))
  (if (eq? (structure-provider-name st) 'markdown)
      (structure-root st)
      ;; a tab whose Language has another provider (never a Markdown command's tab): parse its text
      (parse-document (buffer-substring 0 (buffer-length b) b) #:extensions all-extensions)))

;; Applies `edits` (ast.rkt: sorted, non-overlapping, offsets into the OLD text) to buffer `b`
;; as one undo step: last edit first inside one edit group, so earlier offsets stay valid. In the
;; engine the group is one transaction. Callers set the selection afterwards, once it is closed.
(define (apply-md-edits! b edits)
  (call-with-edit-group
   (lambda ()
     (for ([e (in-list (reverse edits))])
       (replace-range! (edit-start e) (edit-end e) (edit-text e) b)))
   b))

(define (selection-range b) (buffer-selection b))
