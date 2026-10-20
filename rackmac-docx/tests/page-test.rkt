#lang racket/base
;; The page a document is laid out for: the last section's width and margins, in points, and Word's
;; Letter defaults when the file says nothing.
(require rackunit racket/runtime-path "../model.rkt" "../page.rkt" "build.rkt")

(define-runtime-path corpus-dir "corpus")
(define (open-body body) (open-docx (make-package (doc-xml body))))
(define p "<w:p><w:r><w:t>x</w:t></w:r></w:p>")

(test-case "the last section's page width and margins, in points"
  (define g (docx-page-geometry
             (open-body (string-append p "<w:sectPr><w:pgSz w:w=\"11906\" w:h=\"16838\"/>"
                                       "<w:pgMar w:top=\"1440\" w:right=\"1134\" w:bottom=\"1440\" w:left=\"1701\"/></w:sectPr>"))))
  (check-equal? (page-geometry-width g) 595.3)          ; A4
  (check-equal? (page-geometry-left g) 85.05)
  (check-equal? (page-geometry-right g) 56.7)
  (check-= (page-geometry-text-width g) (- 595.3 85.05 56.7) 1e-9))

(test-case "no section, or one that cannot be laid out: Letter with 1 in margins"
  (check-equal? (docx-page-geometry (open-body p)) default-page-geometry)
  (check-equal? (page-geometry-text-width default-page-geometry) 468.0)
  (check-equal? (docx-page-geometry (open-body (string-append p "<w:sectPr><w:pgSz w:w=\"2000\"/><w:pgMar w:left=\"1440\" w:right=\"1440\"/></w:sectPr>")))
                default-page-geometry))

(test-case "the corpus documents have a text column of a page, not a window"
  (for ([f '("pandoc-contract.docx" "pandoc-redline.docx" "textutil-letter.docx")])
    (define g (docx-page-geometry (open-docx (build-path corpus-dir f))))
    (check-true (< 300 (page-geometry-text-width g) 600) f)))
