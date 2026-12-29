#lang racket/base
;; The language of an open program, and the colours of its text, for the window's own commands (Run, Compare). The kind itself is
;; the part rackmac-parts/code (#1056).
(require racket/contract/base racket/path
         (only-in "../rally/rally/editor.rkt" decoration? style-range text-style)
         (only-in "../rackmac-code/languages.rkt" language-of-name) "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/text.rkt" document-text rope-length rope-ref-string) "late.rkt")
(require-late "../rackmac-code/main.rkt" code-spans)
(provide (contract-out
          [language-of (-> document-record? (or/c #f symbol?))]
          [colours-in (-> (or/c #f symbol?) string? (listof decoration?))]))

(define (language-by-first-line rope)
  (define line (rope-ref-string rope 0 (min 200 (rope-length rope))))
  (define said (regexp-match #px"^#![^\r\n]*?(python|racket|node|sh)[0-9.]*(?:[ \t][^\r\n]*)?(?:[\r\n]|$)" line))
  (and said (case (cadr said) [("python") 'python] [("racket") 'racket] [("node") 'javascript] [else 'shell])))

(define (language-of record)
  (define file (document-record-source record))
  (or (and (path? file) (let-values ([(_folder name _dir?) (split-path file)]) (language-of-name (path->string name))))
      (language-by-first-line (document-text (document-record-value record)))))

(define grey (text-style #:color 'text-2))
(define styles (hasheq 'comment grey 'string 'string 'constant 'string 'keyword 'keyword 'name 'keyword))
(define (colours-in language text)
  (if language
      (for/list ([s (in-list (code-spans language text))]) (style-range (car s) (cadr s) (hash-ref styles (caddr s))))
      '()))
