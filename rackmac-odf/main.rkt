#lang racket/base
;; OpenDocument files (docs/OPEN-DOCUMENT.md): texts to change, as .docx documents in memory, and spreadsheets and presentations to read. Presentations are changed with slides-edit.rkt.
(require "as-word.rkt" "from-word.rkt" "package.rkt" "sheets.rkt" "slides.rkt")
(provide open-odf odf-bytes empty-odf-bytes read-odf-sheets read-odf-slides odt->word word->odt)
