#lang racket/base
;; OpenDocument files for tests, from the XML of what is in them.
(require racket/runtime-path racket/file racket/string "../package.rkt" "../../rackmac-docx/office-file.rkt" "../../rackmac-docx/tests/other-prefixes.rkt")
(provide odf sample namespaces in-other-prefixes)
(define-runtime-path data "data")
(define (sample name) (file->bytes (build-path data name)))      ; made-up files that LibreOffice 24.2 wrote
(define namespaces
  (string-append*
   (for/list ([p '(("office" . "office:1.0") ("style" . "style:1.0") ("text" . "text:1.0") ("table" . "table:1.0") ("draw" . "drawing:1.0") ("fo" . "xsl-fo-compatible:1.0")
                   ("svg" . "svg-compatible:1.0") ("number" . "datastyle:1.0") ("presentation" . "presentation:1.0") ("config" . "config:1.0") ("chart" . "chart:1.0"))])
     (format " xmlns:~a=\"urn:oasis:names:tc:opendocument:xmlns:~a\"" (car p) (cdr p)))))
(define (part root . inside)
  (format "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<office:~a~a xmlns:xlink=\"http://www.w3.org/1999/xlink\" xmlns:dc=\"http://purl.org/dc/elements/1.1/\" xmlns:loext=\"urn:org:documentfoundation:names:experimental:office:xmlns:loext:1.0\">~a</office:~a>"
          root namespaces (string-append* inside) root))
;; body: what is in office:text, office:spreadsheet or office:presentation. automatic: its own styles; common: the named ones, and masters what is after them.
(define (odf kind body #:automatic [automatic ""] #:common [common ""] #:masters [masters ""] #:settings [settings #f] #:more [more '()])
  (define outer (case kind [(text) "text"] [(sheets) "spreadsheet"] [else "presentation"]))
  (odf-bytes kind
             (append (list (cons "content.xml" (part "document-content" "<office:automatic-styles>" automatic "</office:automatic-styles><office:body><office:" outer ">" body "</office:" outer "></office:body>"))
                           (cons "styles.xml" (part "document-styles" "<office:styles>" common "</office:styles>" masters)))
                     (if settings (list (cons "settings.xml" (part "document-settings" settings))) '())
                     more)))
;; The same file as a program that uses other prefixes would write it.
(define (in-other-prefixes kind bytes)
  (define f (open-odf bytes kind))
  (odf-bytes kind (for/list ([n (in-list (office-part-names f))] #:unless (string=? n "mimetype"))
                    (define b (office-part f n content-most))
                    (cons n (if (regexp-match? #rx"[.]xml$" n) (with-other-prefixes b) b)))))
