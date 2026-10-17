#lang racket/base
;; One document's full report: content Rackmac does not show as editable text (content.rkt) and
;; the restrictions it carries (protection.rkt), as the view's banner and Show Details list them.
;;     racket rackmac-docx/report.rkt contract.docx
(require racket/list "model.rkt" "content.rkt" "protection.rkt")
(provide docx-report)

(define (docx-report d) (docx-content-report d #:extra (protection-content-items (docx-protection d))))

(module+ main
  (require racket/cmdline)
  (command-line
   #:args (file)
   (define items (docx-report (open-docx file)))
   (define warnings (report-warnings items))
   (printf "~a\n" (cond [(null? warnings) "Everything in this document is shown as editable text, and it carries no restrictions."]
                        [(= 1 (length warnings)) "1 thing in this document needs your attention:"]
                        [else (format "~a things in this document need your attention:" (length warnings))]))
   (for ([i (in-list (sort items string<? #:key content-item-label))]) (printf "- ~a\n" (content-item-message i)))))
