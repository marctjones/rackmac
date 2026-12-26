#lang racket/base
;; RTF files as .docx documents in memory, which Rackmac's one editor of documents shows and changes, and back (docs/RTF.md).
(require racket/contract/base "as-word.rkt" "from-word.rkt")
(provide rtf->word word->rtf
         (contract-out [empty-rtf-bytes (-> bytes?)]))         ; an RTF file with one empty paragraph
(define (empty-rtf-bytes)
  #"{\\rtf1\\ansi\\ansicpg1252\\deff0{\\fonttbl{\\f0\\fswiss\\fcharset0 Arial;}}{\\colortbl;}\n\\pard\\plain\\f0\\fs22\\par\n}")
