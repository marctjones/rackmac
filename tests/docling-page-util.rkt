#lang racket/base
;; What the Docling tests use to read and drive a page (F5+F5b): the page is the tab's engine document
;; (rackmac/text-engine/docling-document.rkt), so the caret, typing, undo and the page's text go to it,
;; not to the tab's text%, which is empty while the page is shown.
;;   (pg b)                 the page's engine document (set-position, insert, delete, undo, redo, ...)
;;   (page-string b [s e])  the words from s to e, as Copy gives them: a head is no text, a break is its
;;                          character (the text% view's document-text)
;;   (page-chars b)         the page one character per position: a head is U+FFFC, a break its
;;                          character (the text% view's document-text #:keep-positions? #t)
;;   (page-caret b)         the caret's position
(require racket/class "../rackmac/docling-edit.rkt"
         (only-in "../rackmac/text-engine/docling-document.rkt" page-clean-text))
(provide (all-from-out "../rackmac/docling-edit.rkt") pg page-string page-chars page-caret)

(define (pg b) (or (page-document b) (error 'pg "no Docling page in ~a" b)))
(define (page-string b [s 0] [e 'eof])
  (define n (page-length b))
  (define e* (if (eq? e 'eof) n (min e n)))
  (page-clean-text (page-state b) (max 0 (min s e*)) e*))
(define (page-chars b) (page-text b 0 (page-length b)))
(define (page-caret b) (send (pg b) get-start-position))
