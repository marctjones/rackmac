#lang racket/base
;; The parser against the trees that Emacs made of tests/files (run.sh makes them again). Emacs is not needed here.
(require racket/file racket/port racket/runtime-path racket/string rackunit "parser.rkt" "compare.rkt")
(define-runtime-path files "files")
(define-runtime-path trees "trees")
;; The named characters that our files use. The extension takes the names of the HTML standard, which has no "to".
(define (entity? name) (and (member name '("alpha" "beta" "there4" "frac12" "to" "nbsp" "Alpha")) #t))

(for ([f (in-list (directory-list files))] #:when (regexp-match? #rx"[.]org$" (path->string f)))
  (define name (path->string f))
  (test-case name
    (define s (string-replace (call-with-input-file (build-path files f) port->string) "\r\n" "\n"))
    (define-values (found _total)
      (differences (without-blank-paragraphs (emacs-tree (build-path trees (string-replace name ".org" ".tree"))) s) (read-org (build-path files f) entity?)))
    (check-equal? (map (lambda (d) (cons (car d) (label (cadr d)))) found) '())
    ;; The chunks are the file.
    (check-equal? (string-append* (map chunk-text (org-text-chunks (read-document s)))) s)))
