#lang rackmac/part
;; Compare with an earlier version: what is different becomes tracked changes in a new document, and both that were compared stay as they are.
(require rackmac/docx rackmac/documents rackmac/shell "format.rkt")
(provide add-compare-commands!)

;; encode: the document -> the bytes of its file as it stands, saved or not, or why not.
(define (add-compare-commands! here encode)
  (add-command! here 'word-compare "Com&pare with Earlier Version\u2026"
                "Shows in a new document what was changed since an earlier version, as tracked changes. Changes that are tracked already count as accepted."
                (lambda (ctx earlier) (compare! ctx (file-read earlier) (encode (context-value ctx)))) #f 40 10 #:menu 'word-review
                #:arguments (list (make-argument 'earlier file-to-read-type #:prompt "The earlier version"))))

(define (compare! ctx earlier later)
  (define compared (if (string? later) later (docx-compared earlier later (author ctx))))
  (when (string? compared) (error compared))
  (void (run-named-command 'open-copy ctx "Comparison.docx" compared)))
