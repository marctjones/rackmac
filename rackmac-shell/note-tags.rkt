#lang racket/base
;; The tags of a note: those written as #name in the text, and those in its front matter under `tags`. Code holds none.
(require racket/contract/base racket/list racket/string
         (prefix-in md: "../rackmac-markdown/main.rkt")
         (only-in "../rackmac-markdown/index.rkt" document-front-matter document-tags))
(provide (contract-out [tags-in (-> string? (listof string?))]))

(define (tags-in text)
  (define doc (md:parse-document text #:extensions md:all-extensions))
  (remove-duplicates (append (map md:tag-name (document-tags doc)) (from-front (document-front-matter doc)))
                     string-ci=?))

(define (from-front fields)
  (define found (for/or ([f (in-list (or fields '()))]) (and (pair? f) (equal? (car f) "tags") f)))
  (cond [(not found) '()]
        [(string? (cdr found)) (filter (lambda (s) (not (string=? s ""))) (string-split (cdr found) #px"[, ]+"))]
        [(list? (cdr found)) (filter string? (cdr found))]
        [else '()]))
