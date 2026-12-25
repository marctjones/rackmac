#lang racket/base
;; The .docx document that as-word.rkt makes, as one for others: without the OpenDocument text in it and all that is said of that, and with what Word asks for
;; and Rackmac does not, so that it is a file like any other.
(require racket/contract/base racket/list racket/string (only-in "../rackmac-docx/package.rkt" package->bytes part part-data part-name pkg pkg-parts read-package) "../rackmac-docx/xml.rkt"
         "as-word.rkt")
(provide (contract-out [word-alone (-> bytes? bytes?)]       ; the same bytes, when there is no such text in it
                       [word-alone-leaves-out (-> bytes? exact-nonnegative-integer?)]))      ; how many shapes, charts and other objects are not in that one

(define (word-alone bytes)
  (cond
    [(word-original bytes)
     (package->bytes
      (pkg (for/list ([p (in-list (pkg-parts (read-package bytes)))] #:unless (string=? (part-name p) original-name))
             (define name (part-name p))
             (define change
               (cond [(string=? name "_rels/.rels") (lambda (root) (without-kids root (lambda (k) (equal? (x-attr k 'Target) original-name))))]
                     [(string=? name "[Content_Types].xml") (lambda (root) (without-kids root (lambda (k) (equal? (x-attr k 'Extension) "odt"))))]
                     [(regexp-match? #rx"^word/[^/]*[.]xml$" name) for-others]
                     [else #f]))
             (if change
                 (let ([xd (bytes->xdoc (part-data p))]) (part name (xdoc->bytes (struct-copy xdoc xd [root (change (xdoc-root xd))]))))
                 p))))]
    [else bytes]))
(define (without-kids e gone?) (struct-copy x e [kids (filter (lambda (k) (not (and (x? k) (gone? k)))) (x-kids e))]))

(define (ours? name) (regexp-match? #rx"^(xmlns:)?odf(:|$)" (symbol->string name)))
(define (word-alone-leaves-out bytes)
  (define (count e) (for/sum ([k (in-list (x-elements e))]) (if (object-without-picture? k) 1 (count k))))
  (if (word-original bytes)
      (for/sum ([p (in-list (pkg-parts (read-package bytes)))] #:when (regexp-match? #rx"^word/[^/]*[.]xml$" (part-name p))) (count (xdoc-root (bytes->xdoc (part-data p)))))
      0))
;; What stands for a thing of the OpenDocument text that has no picture beside it.
(define (object-without-picture? k)
  (case (x-name k) [(w:object) (null? (x-elements k))] [(w:drawing) (not (has-picture? k))] [else #f]))
(define (has-picture? e) (or (eq? (x-name e) 'a:blip) (ormap has-picture? (x-elements e))))

(define (for-others root)
  (define pictures 0)
  (define (clean e [extent #f])
    (define its-extent (or extent (and (eq? (x-name e) 'wp:inline) (x-kid e 'wp:extent))))
    (define kids (append* (for/list ([k (in-list (x-kids e))]) (cond [(not (x? k)) (list k)] [(gone? k) '()] [else (list (clean k its-extent))]))))
    (define attributes (filter (lambda (a) (not (ours? (car a)))) (x-attrs e)))
    (case (x-name e)
      [(wp:inline) (x 'wp:inline (append '((distT . "0") (distB . "0") (distL . "0") (distR . "0")) attributes) kids)]
      [(pic:pic) (x 'pic:pic attributes (whole-picture kids its-extent))]
      [else (struct-copy x e [attrs attributes] [kids kids])]))
  (define (whole-picture kids extent)
    (set! pictures (add1 pictures))
    (define fill (findf (lambda (k) (eq? (x-name k) 'pic:blipFill)) kids))
    (list (x 'pic:nvPicPr '() (list (x 'pic:cNvPr (list (cons 'id (number->string pictures)) (cons 'name (format "Picture ~a" pictures))) '()) (x 'pic:cNvPicPr '() '())))
          (struct-copy x fill [kids (append (x-kids fill) (list (x 'a:stretch '() (list (x 'a:fillRect '() '())))))])
          (x 'pic:spPr '() (list (x 'a:xfrm '() (list (x 'a:off '((x . "0") (y . "0")) '()) (x 'a:ext (if extent (x-attrs extent) '((cx . "914400") (cy . "914400"))) '())))
                                 (x 'a:prstGeom '((prst . "rect")) (list (x 'a:avLst '() '())))))))
  ;; what only marks a thing of the OpenDocument text, which a .docx document cannot have
  (define (gone? k)
    (or (ours? (x-name k))
        (case (x-name k)
          [(w:proofErr) (not (x-attr k 'w:type))]
          [(w:documentProtection) #t]          ; there for a signature, which the copy does not have
          [else (object-without-picture? k)])))
  (clean root))
