#lang racket/base
;; A Docling picture (docling-view.rkt, docs/DOCLING-MODE-DESIGN.md): the image the document
;; carries, scaled to fit the page. Docling stores pictures as data: URIs (often megabytes of
;; base64) or, in its "referenced" mode, as a path next to the JSON; either way the image is
;; decoded only when the picture is first drawn, and its size until then comes from the
;; document's own `image.size`, so a long document with many pictures opens without decoding
;; any that are never scrolled to. A picture whose image cannot be read draws as a labeled box.
;; The page draws it as a replace unit (text-engine/docling-kinds.rkt 'dl-picture); this module
;; finds its bytes.
(require racket/string net/base64)
(provide max-picture-width picture-source)

(define max-picture-width 480)

;; Where a picture's bytes come from: a data: URI's payload, or a relative path under `dir`
;; (never an absolute path, never one that climbs out with ".."). #f when neither.
(define (picture-source uri dir)
  (cond
    [(not (string? uri)) #f]
    ;; matched on the first characters only: the payload can be megabytes, copied only if drawn
    [(regexp-match #rx"^data:image/[a-z+.-]+;base64," uri 0 (min 80 (string-length uri)))
     => (lambda (m)
          (define start (string-length (car m)))
          (lambda () (base64-decode (string->bytes/latin-1 uri (char->integer #\?) start))))]
    [(and dir (not (regexp-match? #rx"^[a-z]+:" uri)) (relative-path? uri)
          (not (member ".." (string-split uri "/"))))
     (define p (build-path dir uri))
     (and (file-exists? p) (lambda () (call-with-input-file p (lambda (in) (read-bytes (file-size p) in)))))]
    [else #f]))
