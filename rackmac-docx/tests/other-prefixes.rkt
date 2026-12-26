#lang racket/base
;; For tests: a part of a file as another program could write it, with other prefixes for the same namespaces.
(require racket/list)
(provide with-other-prefixes strict)
(define (with-other-prefixes bs)
  (define s (bytes->string/utf-8 bs))
  (define prefixes (remove-duplicates (map second (regexp-match* #px"\\sxmlns:([A-Za-z0-9]+)=" s #:match-select values))))
  (define renamed
    (for/fold ([s s]) ([p (in-list prefixes)])
      (regexp-replaces s (list (list (pregexp (format "(\\sxmlns:)~a=" p)) (format "\\1zz~a=" p))
                               (list (pregexp (format "(</?|\\s)~a:([A-Za-z0-9-]+(?:=\"|[\\s/>]))" p)) (format "\\1zz~a:\\2" p))))))
  (string->bytes/utf-8 (regexp-replace* #px"(mc:Ignorable=\")([^\"]*)" renamed
                                        (lambda (_all before names) (string-append before (regexp-replace* #px"[A-Za-z0-9]+" names "zz&"))))))
;; A part as the Strict edition of Office's standard has it: the same names in namespaces of its own.
(define (strict bs)
  (string->bytes/utf-8
   (regexp-replaces (bytes->string/utf-8 bs)
                    '([#rx"http://schemas.openxmlformats.org/officeDocument/2006/" "http://purl.oclc.org/ooxml/officeDocument/"]
                      [#rx"http://schemas.openxmlformats.org/(presentationml|drawingml|spreadsheetml)/2006/" "http://purl.oclc.org/ooxml/\\1/"]))))
