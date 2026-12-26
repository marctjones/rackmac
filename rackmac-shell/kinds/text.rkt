#lang racket/base
;; Text as a kind of document: how its files are read and written. A value is a text with its properties (rackmac/text), which
;; the documents and history parts change and undo. Requiring this module registers it.
(require "../../rackmac-kernel/main.rkt" "../../rackmac-kernel/part/text.rkt")
(provide text-kind)

(define (text s) (make-document (string->rope s)))
(define text-kind
  (make-document-kind 'text
                      #:value/c document?
                      #:decode (lambda (bytes #:source [_source #f]) (make-document (bytes->rope bytes)))
                      #:encode (lambda (v) (rope->bytes (document-text v)))
                      #:empty (lambda () (text ""))
                      #:files '("*.txt" "*.text")
                      #:examples (list (text "") (text "One line") (text "Two\nlines, é and 😀\n"))
                      #:doc "Plain text. Markdown and code are this kind with a grammar."))
(void (register! 'document-kind 'text text-kind #:doc (document-kind-doc text-kind)))
