#lang racket/base
;; The zip package: entries in order, sizes in the local headers (no data descriptors, which ODF's
;; mimetype rule needs), stored entries on request, and relationship and content-type lookups.
(require racket/list rackunit "../model.rkt" "../package.rkt" "build.rkt")

;; Every local file header's general-purpose flags, in archive order.
(define (local-header-flags bs)
  (let loop ([i 0] [acc '()])
    (cond
      [(> (+ i 30) (bytes-length bs)) (reverse acc)]
      [(equal? (subbytes bs i (+ i 4)) #"PK\3\4")
       (define flags (integer-bytes->integer (subbytes bs (+ i 6) (+ i 8)) #f #f))
       (define method (integer-bytes->integer (subbytes bs (+ i 8) (+ i 10)) #f #f))
       (define csize (integer-bytes->integer (subbytes bs (+ i 18) (+ i 22)) #f #f))
       (define nlen (integer-bytes->integer (subbytes bs (+ i 26) (+ i 28)) #f #f))
       (define elen (integer-bytes->integer (subbytes bs (+ i 28) (+ i 30)) #f #f))
       (loop (+ i 30 nlen elen csize) (cons (list (bytes->string/utf-8 (subbytes bs (+ i 30) (+ i 30 nlen))) flags method elen) acc))]
      [else (reverse acc)])))

(test-case "sizes are in the local headers, entries keep their order, and a part can be stored"
  (define p (make-package (doc-xml "<w:p/>")))
  (define bs (package->bytes (package-set p "mimetype" #"application/x-test") #:stored '("mimetype")))
  (define hs (local-header-flags bs))
  (check-equal? (map first hs) '("[Content_Types].xml" "_rels/.rels" "word/document.xml" "mimetype"))
  (check-true (andmap (lambda (h) (not (bitwise-bit-set? (second h) 3))) hs) "no data descriptor (bit 3 clear)")
  (check-true (andmap (lambda (h) (zero? (fourth h))) hs) "no extra field")
  (check-equal? (third (last hs)) 0 "the stored entry is method 0")
  (check-equal? (third (first hs)) 8 "the others are deflated")
  (check-equal? (package-ref (read-package bs) "mimetype") #"application/x-test"))

(test-case "package-set replaces in place and appends what is new"
  (define p (make-package (doc-xml "<w:p/>")))
  (define p2 (package-set (package-set p "word/document.xml" #"<x/>") "word/new.xml" #"<y/>"))
  (check-equal? (package-names p2) '("[Content_Types].xml" "_rels/.rels" "word/document.xml" "word/new.xml"))
  (check-equal? (package-ref p2 "WORD/document.xml") #"<x/>" "part names compare without case"))

(test-case "relationships, targets and content types"
  (define p (make-package (doc-xml "<w:p/>") #:parts (list (cons "word/numbering.xml" "<w:numbering/>"))))
  (check-equal? (main-document-name p) "word/document.xml")
  (check-equal? (rels-name "word/document.xml") "word/_rels/document.xml.rels")
  (check-equal? (rels-name "[Content_Types].xml") "_rels/[Content_Types].xml.rels")
  (check-equal? (map rel-target (part-rels p "word/document.xml")) '("numbering.xml"))
  (check-equal? (resolve-target "word/document.xml" "numbering.xml") "word/numbering.xml")
  (check-equal? (resolve-target "word/document.xml" "../customXml/item1.xml") "customXml/item1.xml")
  (check-equal? (resolve-target "word/document.xml" "/word/media/a.png") "word/media/a.png")
  (check-equal? (content-type p "word/numbering.xml") "application/vnd.openxmlformats-officedocument.wordprocessingml.numbering+xml")
  (check-equal? (content-type p "word/other.xml") "application/xml" "falls back to the extension default")
  (check-exn #rx"^This file cannot be opened: it is damaged, or it is not a [.]docx, [.]xlsx" (lambda () (read-package (package->bytes (pkg (list (part "a.txt" #"x"))))))))

;; ---- files as other programs write them ----
(define plain (package->bytes (make-package (doc-xml "<w:p><w:r><w:t>Hello</w:t></w:r></w:p>"))))
(define (words bytes) (document-text (open-docx bytes)))

(test-case "bytes after the end of the zip, and a comment at its end, are passed over"
  (define end (- (bytes-length plain) 22))
  (define comment #"a PK\5\6 comment that names the record itself")
  (define commented (bytes-append (subbytes plain 0 (+ end 20)) (integer->integer-bytes (bytes-length comment) 2 #f #f) comment))
  (for ([bytes (list (bytes-append plain #"\0") (bytes-append plain #"\r\n and more") commented (bytes-append commented #"\0"))])
    (check-equal? (words bytes) (words plain))
    (check-equal? (docx->bytes (open-docx bytes)) (docx->bytes (open-docx plain)) "and it is saved without them")))

(test-case "folders written with a backslash, and names that start with a slash"
  (define (renamed change) (package->bytes (pkg (for/list ([p (pkg-parts (read-package plain))]) (part (change (part-name p)) (part-data p))))))
  (define its (renamed (lambda (n) (regexp-replace* #rx"/" n "\\\\"))))
  (check-equal? (words its) (words plain))
  (check-equal? (package-names (read-package (docx->bytes (open-docx its)))) (package-names (read-package plain)))
  (check-equal? (words (renamed string-downcase)) (words plain)))
