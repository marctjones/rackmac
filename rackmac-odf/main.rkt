#lang racket/base
;; OpenDocument files, to read (docs/OPEN-DOCUMENT.md).
(require "package.rkt" "sheets.rkt" "slides.rkt" "text.rkt")
(provide open-odf odf-bytes empty-odf-bytes read-odf-sheets read-odf-slides odt->text)
