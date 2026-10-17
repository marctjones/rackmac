#lang racket/base
;; One document's full report: content Rackmac does not show as editable text (content.rkt), the
;; restrictions it carries (protection.rkt) and its fields' state (fields.rkt), as the view's banner
;; and Show Details list them.
;;     racket rackmac-docx/report.rkt contract.docx
(require racket/list "model.rkt" "content.rkt" "protection.rkt" "fields.rkt" "objects.rkt")
(provide docx-report)

(define (docx-report d)
  (docx-content-report d #:extra (append (protection-content-items (docx-protection d)) (field-items d))))

(define (field-items d)
  (define groups (make-hash))
  (for ([f (in-list (docx-fields d))])
    (define what (case (field-status f)
                   [(stale) 'stale-field] [(missing-target) 'missing-target]
                   [(page-dependent) 'page-field] [(word-updates) 'word-field] [else #f]))
    (when what
      (hash-update! groups what (lambda (l) (cons (cons (cons (field-para-id f) 0)
                                                        (if (field-expected f)
                                                            (format "~a reads \"~a\", now \"~a\"" (field-type f) (field-result f) (field-expected f))
                                                            (format "~a ~a" (field-type f) (or (field-target f) ""))))
                                                  l))
                    '())))
  (for/list ([(what l) (in-hash groups)])
    (define all (reverse l))
    (content-item what (what-label what) (what-status what) (length all) (take all (min 5 (length all))))))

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
