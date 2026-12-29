#lang racket/base
;; Who may have what is on the clipboard put into an element (#1063). Rally asks before it reads the clipboard for a paste. The person's own Paste goes wherever the person is,
;; also into a part's field. Any other, such as one that a part's code sets off, goes into what a part made only when that part has the grant (clipboard-read).
;; Reading the clipboard without a paste is not in the libraries for parts at all.
(require racket/contract/base
         (only-in "../rally/rally/element.rkt" element-ancestors set-paste-check!)
         (only-in "../rally/rally/editor.rkt" text-view-run! text-view?)
         "owners.rkt")
(provide
 (contract-out
  ;; Paste as the person asked for it, for Rackmac's own Paste, which looks first at what there is (arrivals.rkt).
  [paste-for-the-person! (-> text-view? any)]))

(define asked-for #f)      ; the text that the person's Paste goes into now, or #f
(define (paste-for-the-person! text)
  (dynamic-wind (lambda () (set! asked-for text))
                (lambda () (text-view-run! text 'paste))
                (lambda () (set! asked-for #f))))

(define (may-paste? el who)
  (or (eq? who 'person)
      (eq? el asked-for)
      ;; an element belongs to whoever made it, or the inputs that it was made from
      (for*/and ([e (in-list (cons el (element-ancestors el)))] [part (in-value (element-part e))] #:when part)
        (part-may? part '(clipboard-read)))))
(set-paste-check! may-paste?)
