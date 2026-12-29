#lang rackmac/part
;; What a person did to a PDF file, as the list of changes that a document of the kind pdf has beside the file's bytes (docs/PDF.md, 2.8). A change is one of rackmac-pdf's.
;; What becomes of a mark that is new goes into the change that made it: a note that was removed again is written nowhere.
(require racket/list racket/match)
(provide new-name with-words without-mark)

;; For a mark that is not in the file yet.
(define (new-name changes)
  (define taken (for/list ([c (in-list changes)] #:when (memq (first c) '(highlight note))) (string->number (substring (second c) 4))))
  (string->immutable-string (format "new-~a" (add1 (apply max 0 taken)))))

;; The mark of this name with other words, said at this time.
(define (with-words changes name words when)
  (define-values (mine others) (partition (lambda (c) (string=? (second c) name)) changes))
  (match mine
    [(list (list 'highlight _ page boxes color _ _ author)) (put changes name (list 'highlight name page boxes color words when author))]
    [(list (list 'note _ page x y _ _ author)) (put changes name (list 'note name page x y words when author))]
    [_ (append others (list (list 'set-mark name words when)))]))
(define (put changes name new) (for/list ([c (in-list changes)]) (if (string=? (second c) name) new c)))

(define (without-mark changes name)
  (define-values (mine others) (partition (lambda (c) (string=? (second c) name)) changes))
  (if (and (pair? mine) (memq (first (first mine)) '(highlight note))) others (append others (list (list 'remove-mark name)))))
