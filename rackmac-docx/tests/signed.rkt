#lang racket/base
;; For the tests of each reader: an Office file with a digital signature, as Office puts one in. It signs nothing.
(require (only-in "../office-file.rkt" open-office-file) (only-in "../package.rkt" package->bytes package-set package-xdoc read-package) "../signature.rkt" "../xml.rkt")
(provide signed-file signed-file?)

(define (signed-file bytes)
  (define (with p name element)
    (define d (package-xdoc p name))
    (package-set p name (struct-copy xdoc d [root (struct-copy x (xdoc-root d) [kids (append (x-kids (xdoc-root d)) (list element))])])))
  (define base "http://schemas.openxmlformats.org/package/2006/relationships")
  (package->bytes
   (for/fold ([p (with (with (read-package bytes) "_rels/.rels"
                         (x 'Relationship `((Id . "sig") (Type . ,(string-append base "/digital-signature/origin")) (Target . "_xmlsignatures/origin.sigs")) '()))
                       "[Content_Types].xml" (x 'Override '((PartName . "/_xmlsignatures/sig1.xml") (ContentType . "application/vnd.openxmlformats-package.digital-signature-xmlsignature+xml")) '()))])
             ([its (list (cons "_xmlsignatures/origin.sigs" #"") (cons "_xmlsignatures/sig1.xml" #"<Signature/>")
                         (cons "_xmlsignatures/_rels/origin.sigs.rels"
                               (string->bytes/utf-8 (format "<Relationships xmlns=\"~a\"><Relationship Id=\"rId1\" Type=\"~a/digital-signature/signature\" Target=\"sig1.xml\"/></Relationships>" base base))))])
     (package-set p (car its) (cdr its)))))
(define (signed-file? bytes) (office-file-signed? (open-office-file bytes #:not-one "?" #:locked "?")))
