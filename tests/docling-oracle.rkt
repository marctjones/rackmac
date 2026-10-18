#lang racket/base
;; The optional docling-core oracle (docs/DOCLING-MODE-DESIGN.md §7): when Python and `docling-core`
;; are installed, a saved document is loaded with `DoclingDocument.load_from_json` (pydantic
;; validates every field and the tree) and exported to Markdown (which walks it in reading order).
;; Without them nothing is checked and the tests that use it say so once. Like rackmac-markdown's
;; `commonmark` oracle, it needs nothing installed to run the suite.
(require racket/system racket/port racket/file racket/string)
(provide docling-core-available? validate-with-docling-core)

(define python (or (find-executable-path "python3") (find-executable-path "python")))

(define script #<<PY
import sys
from docling_core.types.doc import DoclingDocument
bad = 0
for path in sys.argv[1:]:
    try:
        d = DoclingDocument.load_from_json(path)
        d.export_to_markdown()
    except Exception as e:
        bad += 1
        print("INVALID " + path + ": " + type(e).__name__ + ": " + str(e).replace("\n", " ")[:400])
print("checked", len(sys.argv) - 1, "invalid", bad)
PY
  )

(define available
  (and python
       (parameterize ([current-output-port (open-output-nowhere)] [current-error-port (open-output-nowhere)])
         (system* python "-I" "-c" "import docling_core.types.doc"))))
(define (docling-core-available?) (and available #t))

;; Validates JSON texts (strings); returns '() or a list of (index . problem), the index of the text
;; in `texts`. Always '() when the oracle is not available.
(define (validate-with-docling-core texts)
  (cond
    [(not available) '()]
    [else
     (define dir (make-temporary-file "docling-oracle~a" 'directory))
     (define paths
       (for/list ([t (in-list texts)] [i (in-naturals)])
         (define p (build-path dir (format "doc~a.json" i)))
         (call-with-output-file p (lambda (o) (write-string t o)))
         (path->string p)))
     (define out (open-output-string))
     (parameterize ([current-output-port out] [current-error-port out])
       (apply system* python "-I" "-c" script paths))
     (delete-directory/files dir)
     (for*/list ([l (in-list (string-split (get-output-string out) "\n"))]
                 [m (in-value (regexp-match #rx"^INVALID .*doc([0-9]+)[.]json: (.*)$" l))]
                 #:when m)
       (cons (string->number (cadr m)) (caddr m)))]))
