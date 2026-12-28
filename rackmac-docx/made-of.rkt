#lang racket/base
;; A .docx document that is only ever in memory and was made of a file in another format, which it carries along (docs/OPEN-DOCUMENT.md, section 5, and docs/RTF.md), and the
;; same document as one for others: without that file and all that is said of it, and with what Word asks for and Rackmac does not.
;; What is said of the file stands in names that no .docx document has, which begin with odf: or rtf:.
(require racket/contract/base racket/list "office-file.rkt" (only-in "package.rkt" package->bytes package-ref part part-data part-name pkg pkg? pkg-parts read-package) "xml.rkt")
(define kind/c (or/c 'odt 'rtf))
(provide
 (contract-out
  [word-original (-> bytes? (or/c #f bytes?))]         ; the file that a .docx document was made of, or #f
  [original-kind (-> bytes? (or/c #f kind/c))]         ; and its format
  [original-in (-> pkg? kind/c (or/c #f bytes?))]
  ;; document: its w:document. parts: (list name root) or (list name root relations) each. relations: (list id type target external?), the last first. media: (cons name bytes), the last first
  [word-package (-> x? list? list? list? kind/c bytes? pkg?)]
  [word-alone (-> bytes? bytes?)]                      ; the same bytes, when there is no such file in it
  [word-alone-leaves-out (-> bytes? exact-nonnegative-integer?)]))      ; how many shapes, charts and other objects are not in that one

(define office "http://schemas.openxmlformats.org/officeDocument/2006/relationships")
(define (original-name kind) (if (eq? kind 'odt) "odf/embeddings/original.odt" "rtf/embeddings/original.rtf"))
(define kinds '(odt rtf))
(define (its-original? name) (and (member name (map original-name kinds)) #t))
(define (found bytes)                ; (cons kind file), or #f
  (define f (with-handlers ([exn:fail:user? (lambda (_) #f)]) (open-office-file bytes #:not-one "" #:locked "")))
  (and f (for/or ([kind (in-list kinds)]) (let ([its (office-part f (original-name kind) (* 1024 1024 1024))]) (and its (cons kind its))))))
(define (word-original bytes) (let ([f (found bytes)]) (and f (cdr f))))
(define (original-kind bytes) (let ([f (found bytes)]) (and f (car f))))
(define (original-in p kind) (package-ref p (original-name kind)))

(define (word-package document parts relations media kind original)
  (define (xml root) (xdoc->bytes (xdoc 'utf-8 "version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"" "\r\n" '() root '())))
  (define relations-space "http://schemas.openxmlformats.org/package/2006/relationships")
  (define (address type) (if (string=? type "commentsExtended") "http://schemas.microsoft.com/office/2011/relationships/commentsExtended" (string-append office "/" type)))
  (define (relation id type target outside?) (x 'Relationship (append (list (cons 'Id id) (cons 'Type type) (cons 'Target target)) (if outside? '((TargetMode . "External")) '())) '()))
  (define (relations-xml all)
    (xml (x 'Relationships (list (cons 'xmlns relations-space)) (for/list ([r (in-list (reverse all))]) (relation (first r) (address (second r)) (third r) (fourth r))))))
  (define main-type "application/vnd.openxmlformats-officedocument.wordprocessingml.")
  (define (override name type) (x 'Override (list (cons 'PartName (string-append "/word/" name ".xml")) (cons 'ContentType (string-append main-type type "+xml"))) '()))
  (pkg
    (append
     (list (part "[Content_Types].xml"
                 (xml (x 'Types '((xmlns . "http://schemas.openxmlformats.org/package/2006/content-types"))
                         (append (for/list ([d (in-list '(("rels" . "application/vnd.openxmlformats-package.relationships+xml") ("xml" . "application/xml") ("odt" . "application/vnd.oasis.opendocument.text") ("rtf" . "application/rtf")
                                                          ("png" . "image/png") ("jpeg" . "image/jpeg") ("gif" . "image/gif") ("bmp" . "image/bmp") ("svg" . "image/svg+xml") ("emf" . "image/x-emf") ("wmf" . "image/x-wmf") ("tiff" . "image/tiff")))])
                                   (x 'Default (list (cons 'Extension (car d)) (cons 'ContentType (cdr d))) '()))
                                 (list (override "document" "document.main"))
                                 (for/list ([p (in-list parts)]) (override (first p) (regexp-replace #rx"[0-9]+$" (first p) "")))))))
           (part "_rels/.rels" (xml (x 'Relationships (list (cons 'xmlns relations-space))
                                       (list (relation "rId1" (address "officeDocument") "word/document.xml" #f) (relation "rId2" (format "urn:rackmac:~a:original" kind) (original-name kind) #f)))))
           (part "word/document.xml" (xml document))
           (part "word/_rels/document.xml.rels" (relations-xml relations)))
     (append* (for/list ([p (in-list parts)])
                (cons (part (string-append "word/" (first p) ".xml") (xml (second p)))
                      (if (and (pair? (cddr p)) (pair? (third p))) (list (part (string-append "word/_rels/" (first p) ".xml.rels") (relations-xml (third p)))) '()))))
     (for/list ([m (in-list (reverse media))]) (part (string-append "word/" (car m)) (cdr m)))
     (list (part (original-name kind) original)))))


;; ---- for others -------------------------------------------------------------------------------------

(define (word-alone bytes)
  (cond
    [(word-original bytes)
     (package->bytes
      (pkg (for/list ([p (in-list (pkg-parts (read-package bytes)))] #:unless (its-original? (part-name p)))
             (define name (part-name p))
             (define change
               (cond [(string=? name "_rels/.rels") (lambda (root) (without-kids root (lambda (k) (its-original? (x-attr k 'Target)))))]
                     [(string=? name "[Content_Types].xml") (lambda (root) (without-kids root (lambda (k) (member (x-attr k 'Extension) '("odt" "rtf")))))]
                     [(regexp-match? #rx"^word/[^/]*[.]xml$" name) for-others]
                     [else #f]))
             (if change
                 (let ([xd (bytes->xdoc (part-data p))]) (part name (xdoc->bytes (struct-copy xdoc xd [root (change (xdoc-root xd))]))))
                 p))))]
    [else bytes]))
(define (without-kids e gone?) (struct-copy x e [kids (filter (lambda (k) (not (and (x? k) (gone? k)))) (x-kids e))]))

(define (ours? name) (regexp-match? #rx"^(xmlns:)?(odf|rtf)(:|$)" (symbol->string name)))
(define (word-alone-leaves-out bytes)
  (define (count e) (for/sum ([k (in-list (x-elements e))]) (if (object-without-picture? k) 1 (count k))))
  (if (word-original bytes)
      (for/sum ([p (in-list (pkg-parts (read-package bytes)))] #:when (regexp-match? #rx"^word/[^/]*[.]xml$" (part-name p))) (count (xdoc-root (bytes->xdoc (part-data p)))))
      0))
;; What stands for a thing of the file that has no picture beside it.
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
  ;; what only marks a thing of the file, which a .docx document cannot have
  (define (gone? k)
    (or (ours? (x-name k))
        (case (x-name k)
          [(w:proofErr) (not (x-attr k 'w:type))]
          [(w:documentProtection) #t]          ; there for a signature, which the copy does not have
          [else (object-without-picture? k)])))
  (clean root))
