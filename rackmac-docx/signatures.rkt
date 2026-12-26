#lang racket/base
;; A signature block (docs/WORD-PROCESSOR.md): a table without lines, with a column for each party and two of them side by side, that is not broken over two pages.
(require racket/contract/base racket/list
         "model.rkt" "references.rkt" "revision-changes.rkt" "sections.rkt" "xml.rkt" (submod "ops.rkt" internals) (only-in "ops.rkt" call-with-id-source))
(provide (contract-out
          ;; Where the place is, as with-blocks has it.
          [with-signatures (-> docx? exact-nonnegative-integer? (non-empty-listof string?) track/c docx?)]))

(define line (make-string 30 #\_))
(define (with-signatures d at parties track)
  ;; as wide as the text there; a file whose sections cannot be read has it as wide as on Letter
  (define width (with-handlers ([exn:fail:user? (lambda (_e) 9360)]) (inexact->exact (round (text-width (list-ref (docx-pages d) (section-number-at d at)))))))
  (define (paragraph words #:bold? [bold? #f])
    (define r (run '() (and bold? (x 'w:rPr '() (list (x 'w:b '() '()) (x 'w:bCs '() '())))) (list (mk-t words))))
    (define p (para #f '() (x 'w:pPr '() (list (x 'w:keepNext '() '()) (x 'w:spacing '((w:before . "0") (w:after . "160")) '())))
                    (cond [(string=? words "") '()] [track (list (rev 'ins (attributes track) (list r)))] [else (list r)])))
    (if track (with-break-state p track #f) p))
  (define (signing party)
    (cell '() (cons (x 'w:tcPr '() (list (x 'w:tcW (list (cons 'w:w (number->string (quotient width 2))) '(w:type . "dxa")) '())))
                    (if party
                        (cons (paragraph party #:bold? #t) (for/list ([what (in-list '("By:" "Name:" "Title:" "Date:"))]) (paragraph (string-append what " " line))))
                        (list (paragraph ""))))))
  (define (pairs l) (cond [(null? l) '()] [(null? (rest l)) (list (list (first l) #f))] [else (cons (take l 2) (pairs (drop l 2)))]))
  (call-with-id-source d
    (lambda ()
      (define rows
        (for/list ([pair (in-list (pairs parties))])
          (row '() (cons (x 'w:trPr '() (append (list (x 'w:cantSplit '() '())) (if track (list (x 'w:ins (attributes track) '())) '()))) (map signing pair)))))
      (define column (x 'w:gridCol (list (cons 'w:w (number->string (quotient width 2)))) '()))
      (with-blocks d at
        (list (tbl '() (list* (x 'w:tblPr '() (list (x 'w:tblW (list (cons 'w:w (number->string width)) '(w:type . "dxa")) '()) (x 'w:tblLayout '((w:type . "fixed")) '())))
                              (x 'w:tblGrid '() (list column column)) rows)))))))
