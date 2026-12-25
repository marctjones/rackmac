#lang racket/base
;; A document that is edited reads the same as one read from the start: random edits, one after another, in every file, also with the line ends of Windows.
(require racket/file racket/list racket/port racket/runtime-path racket/string rackunit "parser.rkt")
(define-runtime-path files "files")
(define pieces
  '("a" " " "\n" "\n\n" "\n\n\n" "*" "* " "\n* H\n" "\n** TODO x :t:\n" "#+begin_src sh\n" "#+end_src\n" "\n#+begin_quote\n" "\n#+end_quote\n" ":d:\n" ":END:\n"
    ":PROPERTIES:\n" "- " "\n- b\n" "  " "| x |" "#+TODO: A | B\n" "* A b\n" "<<<word>>>" "word" "[fn:1] " "\\begin{a}\n" "\\end{a}\n" "# c\n" "SCHEDULED: <2026-01-02 Fri>\n"))
(define (same? a b) (and (equal? (org-text-tree a) (org-text-tree b)) (equal? (settings-states (org-text-settings a)) (settings-states (org-text-settings b)))))

(define rounds (let ([v (getenv "ROUNDS")]) (if v (string->number v) 60)))
(parameterize ([current-pseudo-random-generator (make-pseudo-random-generator)])
  (random-seed 1016)
  (for ([f (in-list (append (directory-list files #:build? #t)
                            (let ([more (getenv "MORE")]) (if more (find-files (lambda (p) (regexp-match? #rx"[.]org$" (path->string p))) more) '()))))]
        #:when #t [windows? (in-list '(#f #t))])
    (define (ends s) (if windows? (regexp-replace* #rx"\r?\n" s "\r\n") s))
    (define-values (_b name _d) (split-path f))
    (test-case (format "~a~a" name (if windows? ", Windows" ""))
      (for/fold ([d (read-document (ends (call-with-input-file f port->string)))] #:result (void)) ([i (in-range rounds)])
        (define s (org-text-text d))
        (define n (string-length s))
        (define from (random (add1 n)))
        (define to (if (zero? (random 3)) (min n (+ from (random 30))) from))
        (define new (if (and (> to from) (zero? (random 2))) "" (ends (list-ref pieces (random (length pieces))))))
        (define next (org-text-edit d from to new))
        (define text (string-append (substring s 0 from) new (substring s to)))
        (define fresh (read-document text))
        (unless (and (string=? (org-text-text next) text) (same? next fresh))
          (fail (format "round ~a: ~s to ~s replaced by ~s in\n~s" i from to new s)))
        next))))
