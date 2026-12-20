#lang racket/base
;; The rackmac-docx library (docs/RICH-DOCUMENTS-DESIGN.md §2), for the app's own modules, found
;; the way markdown-lib.rkt finds rackmac-markdown: in a checkout (and a --link install) it is the
;; sibling directory ../rackmac-docx, exactly the file tests require by relative path, so app and
;; tests share one instance; installed on its own (copy install, `raco exe`), it is the installed
;; `rackmac-docx` collection. Decided at compile time.
;;
;; The sibling is looked for by walking up from this file's directory (up to four levels), so the lookup
;; does not depend on where this file sits (rackmac/ today, rackmac/ext/word/ after Word's move): the
;; require becomes "../rackmac-docx/main.rkt", "../../../rackmac-docx/main.rkt" and so on. The file name is
;; built from pieces on purpose: tools/move-feature.rkt rewrites a moved file's own relative ".rkt"
;; string literals, and none here names a module relative to this file.
(require (for-syntax racket/base racket/list racket/string))

(define-syntax (require+provide-docx stx)
  ;; This file's directory: the load-relative directory while it is being compiled, else (e.g.
  ;; expanded from a string) the syntax source's directory.
  (define src (syntax-source stx))
  (define dir (or (current-load-relative-directory)
                  (and (path? src) (let-values ([(d n dir?) (split-path src)]) d))))
  (define main-file (string-append "main" ".rkt"))
  (define ups                                    ; how many levels up the sibling directory is, or #f
    (and (path? dir)
         (for/first ([k (in-range 1 5)]
                     #:when (file-exists? (apply build-path dir (append (make-list k 'up) (list "rackmac-docx" main-file)))))
           k)))
  (define mp (if ups
                 (string-join (append (make-list ups "..") (list "rackmac-docx" main-file)) "/")
                 'rackmac-docx))
  (datum->syntax stx `(begin (require ,mp) (provide (all-from-out ,mp)))))

(require+provide-docx)
