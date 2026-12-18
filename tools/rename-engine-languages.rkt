#lang racket/base
;; Wave 3, R: the text engine's Languages take the old names. The mechanical half of the rename, kept
;; so it can run again on a newer `main` (docs/PLAN-2026-12-13-MERGE-AND-ARCHITECTURE.md, R's row):
;;
;;   plain-text-engine-mode -> text-mode       markdown-engine-mode -> markdown-mode
;;   <name>-engine-mode     -> <name>-mode      (each code Language's engine child, the tests' own too)
;;
;; and the identifiers that carried "-engine-mode" without naming a Language:
;;
;;   claimed-engine-mode(/ancestors) -> claimed-engine-language(/ancestors)
;;   register-engine-mode!           -> register-engine-language!
;;   code-engine-mode?               -> code-engine-language?
;;   plain-text-engine-mode-name     -> text-mode-name      markdown-engine-mode-name -> markdown-mode-name
;;   (code-engine-mode-of 'x)        -> 'x                  (a code Language is its own engine Language)
;;
;; A list that named both, the old name and its engine twin, keeps the old name once:
;; '(markdown-mode markdown-engine-mode) -> '(markdown-mode).
;;
;; Every tracked .rkt file but this one, in code and tests; docs/ keeps its history. Running it again
;; changes nothing. The hand edits that go with it (the define-modes folded, the twin tables gone) are
;; listed in R's As-built note.
;;
;;   racket tools/rename-engine-languages.rkt           rewrite the files, list the ones changed
;;   racket tools/rename-engine-languages.rkt --check   change nothing; list every *-engine-mode left
;;                                                      (exit 1 when there is one)
(require racket/system racket/port racket/string racket/list racket/file racket/cmdline)

;; Characters of a Racket identifier as these files write them (no |quoting|).
(define id "[A-Za-z0-9!$%&*+./:<=>?@^_~-]")
(define (token s) (string-append "(?<!" id ")" s "(?!" id ")"))
(define (rx s) (pregexp (token s)))

;; (pattern . replacement), applied in order to each file's whole text.
(define rules
  (list
   ;; a list naming both a Language and its engine twin keeps the Language once
   (cons (pregexp (string-append (token "text-mode") "\\s+" (token "plain-text-engine-mode"))) "text-mode")
   (cons (pregexp (string-append (token "plain-text-engine-mode") "\\s+" (token "text-mode"))) "text-mode")
   (cons (pregexp (string-append "(?<!" id ")([a-z0-9][a-z0-9-]*)-mode\\s+\\1-engine-mode(?!" id ")")) "\\1-mode")
   (cons (pregexp (string-append "(?<!" id ")([a-z0-9][a-z0-9-]*)-engine-mode\\s+\\1-mode(?!" id ")")) "\\1-mode")
   ;; (memq 'markdown-mode chain) (memq 'markdown-engine-mode chain)
   (cons (pregexp "\\(memq '([a-z0-9-]+)-mode ([^()\\s]+)\\)\\s+\\(memq '\\1-engine-mode \\2\\)") "(memq '\\1-mode \\2)")
   ;; a code Language is its own engine Language
   (cons (pregexp (string-append "\\(code-engine-mode-of\\s+('" id "+)\\)")) "\\1")
   (cons (pregexp (string-append "\\s+" (token "code-engine-mode-of"))) "")
   ;; identifiers that are not Languages
   (cons (rx "claimed-engine-mode/ancestors") "claimed-engine-language/ancestors")
   (cons (rx "claimed-engine-mode") "claimed-engine-language")
   (cons (rx "register-engine-mode!") "register-engine-language!")
   (cons (rx "code-engine-mode\\?") "code-engine-language?")
   (cons (rx "plain-text-engine-mode-name") "text-mode-name")
   (cons (rx "markdown-engine-mode-name") "markdown-mode-name")
   ;; the Languages
   (cons (rx "plain-text-engine-mode") "text-mode")
   (cons (pregexp (string-append "(?<!" id ")([a-z0-9][a-z0-9-]*)-engine-mode(?!" id ")")) "\\1-mode")))

(define (rename text)
  (for/fold ([t text]) ([r (in-list rules)])
    (regexp-replace* (car r) t (cdr r))))

(define leftover (pregexp (string-append "[A-Za-z0-9-]*-engine-mode" id "*")))

(define this-file "tools/rename-engine-languages.rkt")

(define (tracked-rkt-files)
  (define out (with-output-to-string (lambda () (system "git ls-files -z -- '*.rkt'"))))
  (filter (lambda (f) (and (not (string=? f "")) (not (string=? f this-file)) (file-exists? f)))
          (string-split out "\0")))

(define check? (make-parameter #f))
(command-line #:once-each [("--check") "Change nothing; list what is left" (check? #t)])

(unless (directory-exists? ".git")
  (unless (file-exists? ".git")
    (raise-user-error 'rename-engine-languages "run it from the repository's top folder")))

(define files (tracked-rkt-files))
(cond
  [(check?)
   (define hits
     (for*/list ([f (in-list files)]
                 [(line n) (in-parallel (file->lines f) (in-naturals))]
                 #:when (regexp-match? leftover line))
       (printf "~a:~a: ~a\n" f (add1 n) (string-trim line))
       f))
   (printf "~a line(s) still name an *-engine-mode\n" (length hits))
   (exit (if (null? hits) 0 1))]
  [else
   (define changed
     (for/list ([f (in-list files)]
                #:when (let* ([old (file->string f)] [new (rename old)])
                         (and (not (string=? old new))
                              (begin (call-with-output-file f #:exists 'truncate/replace
                                       (lambda (o) (write-string new o)))
                                     #t))))
       (printf "~a\n" f)
       f))
   (printf "~a file(s) changed\n" (length changed))])
