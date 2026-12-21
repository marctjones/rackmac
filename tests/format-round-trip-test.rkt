#lang racket/base
;; The format libraries' byte round trip through the lens-law harness (rackmac#727,
;; rackmac-lens/state.rkt), so every library states the same law the same way and a failure names
;; the file. The libraries' own tests check much more; this is the law the format split rests on.
;;
;;   .docx      the public corpus (rackmac-docx/tests/corpus). Compared part by part (names, order,
;;              bytes) until #798 keeps the zip records: the container is rewritten today.
;;   Markdown   source-first (owner decision D2): the file's text is what is saved, so the law is on
;;              the serializer's own output, which must read and write back byte for byte. The
;;              corpus is the extension corpus and 200 generated documents.
(require rackunit racket/file racket/list racket/runtime-path racket/path
         "../rackmac-lens/main.rkt" "../rackmac-lens/state.rkt"
         "../rackmac-docx/package.rkt" (only-in "../rackmac-docx/model.rkt" open-docx docx->bytes)
         (only-in "../rackmac-markdown/main.rkt" parse-document document->markdown all-extensions)
         "../rackmac-markdown/tests/ext-corpus.rkt" "../rackmac-markdown/tests/doc-gen.rkt")

(define-runtime-path docx-corpus "../rackmac-docx/tests/corpus")

(define (report fs) (if (null? fs) "" (lens-failure->string (car fs))))

;; #798: the parts, in order, byte for byte; the zip around them is not compared yet.
(define (same-parts? a b)
  (equal? (for/list ([p (in-list (pkg-parts (read-package a)))]) (cons (part-name p) (part-data p)))
          (for/list ([p (in-list (pkg-parts (read-package b)))]) (cons (part-name p) (part-data p)))))

(test-case ".docx: read then write gives the same parts back"
  (define files (for/list ([f (in-list (sort (directory-list docx-corpus #:build? #t) string<? #:key path->string))]
                           #:when (regexp-match? #rx"[.]docx$" (path->string f)))
                  (cons (path->string (file-name-from-path f)) (file->bytes f))))
  (check-true (>= (length files) 5) "the public corpus is present")
  (define fs (round-trip-failures #:corpus files
                                  #:read (lambda (bs) (open-docx (read-package bs)))
                                  #:write docx->bytes
                                  #:same? same-parts?))
  (check-true (null? fs) (report fs)))

(test-case "Markdown: the serializer's output reads and writes back byte for byte"
  (define sources (append ext-corpus (for/list ([seed (in-range 200)]) (generate-document seed))))
  (define (canonical md) (document->markdown (parse-document md #:extensions all-extensions)))
  (define files (for/list ([md (in-list sources)] [i (in-naturals)])
                  (cons i (string->bytes/utf-8 (canonical md)))))
  (define fs (round-trip-failures #:corpus files
                                  #:read (lambda (bs) (parse-document (bytes->string/utf-8 bs) #:extensions all-extensions))
                                  #:write (lambda (d) (string->bytes/utf-8 (document->markdown d)))))
  (check-true (null? fs) (report fs)))
