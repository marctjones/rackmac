#lang racket/base
;; The rackmac-docx library (docs/RICH-DOCUMENTS-DESIGN.md §2), for the app's own modules, found
;; the way markdown-lib.rkt finds rackmac-markdown: in a checkout (and a --link install) it is the
;; sibling directory ../rackmac-docx, exactly the file tests require by relative path, so app and
;; tests share one instance; installed on its own (copy install, `raco exe`), it is the installed
;; `rackmac-docx` collection. Decided at compile time.
(require (for-syntax racket/base))

(define-syntax (require+provide-docx stx)
  ;; This file's directory: the load-relative directory while it is being compiled, else (e.g.
  ;; expanded from a string) the syntax source's directory.
  (define src (syntax-source stx))
  (define dir (or (current-load-relative-directory)
                  (and (path? src) (let-values ([(d n dir?) (split-path src)]) d))))
  (define sibling (and (path? dir) (build-path dir 'up "rackmac-docx" "main.rkt")))
  (define mp (if (and sibling (file-exists? sibling)) "../rackmac-docx/main.rkt" 'rackmac-docx))
  (datum->syntax stx `(begin (require ,mp) (provide (all-from-out ,mp)))))

(require+provide-docx)
