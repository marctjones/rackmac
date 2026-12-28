#lang racket/base
;; The digital signature of an Office file, which holds for its bytes as they were signed. A file that is written with changes has none: other programs would
;; say of the old one that it is not valid. The person is told before the first change (rackmac-shell/held.rkt).
(require racket/contract/base racket/list racket/string "office-file.rkt" (only-in "package.rkt" package-names package-ref package-set package-without package-xdoc pkg?) "xml.rkt")
(provide
 (contract-out
  [office-file-signed? (-> office-file? boolean?)]
  [signature-lost string?]                               ; what the person is told of one that is
  [package-without-signature (-> pkg? pkg?)]))           ; the same package when it has none

(define signature-lost "It is digitally signed, and saving a change to it takes the signature out.")
(define folder "_xmlsignatures/")
(define (in-folder? name) (string-prefix? (part-key name) folder))
(define (origin? r) (regexp-match? #rx"/digital-signature/origin$" (x-attr r 'Type "")))
(define relations (relations-name ""))
(define types "[Content_Types].xml")

(define (office-file-signed? f)
  (or (ormap in-folder? (office-part-names f)) (ormap origin? (named (office-tree f relations) "Relationship"))))

(define (package-without-signature p)
  (define root-relations (package-xdoc* p relations))
  (define origins (filter origin? (if root-relations (named (xdoc-root root-relations) "Relationship") '())))
  (define origin-names (for/list ([r (in-list origins)]) (part-key (resolve-target "" (x-attr r 'Target "")))))
  (define (its? name) (or (in-folder? name) (and (member (part-key name) (append origin-names (map (lambda (n) (part-key (relations-name n))) origin-names))) #t)))
  (define gone (filter its? (package-names p)))
  (cond
    [(and (null? gone) (null? origins)) p]
    [else
     (define without-parts (for/fold ([p p]) ([name (in-list gone)]) (package-without p name)))
     (define (without p name gone?)
       (define d (package-xdoc* p name))
       (if d (package-set p name (struct-copy xdoc d [root (struct-copy x (xdoc-root d) [kids (filter-not (lambda (k) (and (x? k) (gone? k))) (x-kids (xdoc-root d)))])])) p))
     (without (without without-parts relations origin?)
              types (lambda (k) (and (string=? (local-name k) "Override") (its? (x-attr k 'PartName "")))))]))
(define (package-xdoc* p name) (and (package-ref p name) (package-xdoc p name)))
