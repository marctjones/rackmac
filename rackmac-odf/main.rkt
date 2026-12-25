#lang racket/base
;; OpenDocument files (docs/OPEN-DOCUMENT.md): texts to change, as .docx documents in memory, and spreadsheets and presentations to read.
(require "as-word.rkt" "from-word.rkt" "package.rkt" "sheets.rkt" "slides.rkt" "word-alone.rkt")
(provide open-odf odf-bytes empty-odf-bytes read-odf-sheets read-odf-slides odt->word word-original word->odt word-alone word-alone-leaves-out)
