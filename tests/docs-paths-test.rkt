#lang racket/base
;; The README and docs/DEVELOPMENT.md name modules and files; when one moves, the docs must follow (Closing,
;; 2026-12-20). Two checks:
;; 1. Every module path in a `(require ...)` of a fenced Racket block names a module file in the tree, and every
;;    `rackmac/...`, `tests/...`, `tools/...`, `docs/...`, `.github/...` or sibling-library path in backticks names a
;;    file or folder in the tree. A path the docs name because it is gone (the README's "What
;;    changed" subsection, which lists old require paths) is not checked; any other exception is in `allowed` with its
;;    reason. Never delete history to make this pass.
;; 2. Each fenced block that starts with `#lang` loads as a person's extension (with the built-ins loaded through the
;;    loader, rule 6: no static require of ext/ here) and unloads again, with nothing said in the Activity log.
;;
;; What it leaves out, so nobody assumes more: Markdown link targets and paths not in backticks; CLAUDE.md and every
;; other document; names (functions, commands, hooks, menu places, environment variables, load-order numbers), which
;; only a reader checks; fenced blocks not tagged `racket`; Racket fragments with no `#lang` line (the toolbar, context
;; menu and status examples: the live-check list has them); and launch points, which no test runs, so the launch
;; example's function is never called.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/file racket/list racket/string racket/path racket/runtime-path
         (only-in "../rackmac/eval.rkt" load-extension! load-builtin-extensions!)
         (only-in "../rackmac/owner.rkt" unload-extension!)
         (only-in "../rackmac/hook.rkt" add-hook! remove-hook!)
         (only-in "../rackmac/platform.rkt" config-dir))

(define-runtime-path root "..")
(define docs '("README.md" "docs/DEVELOPMENT.md"))

;; Paths named on purpose although they are not in the tree, outside "What changed": (document path reason). An entry
;; needs its reason, and the last test fails when its path comes back.
(define allowed
  '(("docs/DEVELOPMENT.md" "docs/HANDOFF.md" "removed 2026-12-10; named as history, with `git log` to find it")))

;; ---- reading the documents -----------------------------------------------------------------------------------------

;; A document's lines outside the "What changed" subsection (from its heading to the next ## heading).
(define (checked-lines doc)
  (let loop ([ls (file->lines (build-path root doc))] [skip? #f] [acc '()])
    (cond
      [(null? ls) (reverse acc)]
      [(regexp-match? #rx"^### What changed" (car ls)) (loop (cdr ls) #t acc)]
      [(regexp-match? #rx"^## " (car ls)) (loop (cdr ls) #f (cons (car ls) acc))]
      [skip? (loop (cdr ls) #t acc)]
      [else (loop (cdr ls) #f (cons (car ls) acc))])))

;; Fenced blocks: (list lang-tag text), from ``` lines.
(define (fenced-blocks lines)
  (let loop ([ls lines] [in #f] [body '()] [acc '()])
    (cond
      [(null? ls) (reverse acc)]
      [(and (not in) (regexp-match #px"^\\s*```(\\S*)\\s*$" (car ls)))
       => (lambda (m) (loop (cdr ls) (if (equal? (cadr m) "") "plain" (cadr m)) '() acc))]
      [(and in (regexp-match? #px"^\\s*```\\s*$" (car ls)))
       (loop (cdr ls) #f '() (cons (list in (string-join (reverse body) "\n")) acc))]
      [in (loop (cdr ls) in (cons (car ls) body) acc)]
      [else (loop (cdr ls) #f '() acc)])))

;; The lines outside fenced blocks.
(define (prose-lines lines)
  (let loop ([ls lines] [in? #f] [acc '()])
    (cond
      [(null? ls) (reverse acc)]
      [(regexp-match? #px"^\\s*```" (car ls)) (loop (cdr ls) (not in?) acc)]
      [in? (loop (cdr ls) #t acc)]
      [else (loop (cdr ls) #f (cons (car ls) acc))])))

;; ---- resolving -----------------------------------------------------------------------------------------------------

;; A glob (* within a segment, ** across segments) as a regexp over paths relative to the checkout.
(define (glob->regexp g)
  (pregexp (string-append "^"
                          (regexp-replace* #rx"\\\\[*]\\\\[*]/?|\\\\[*]" (regexp-quote g)
                                           (lambda (m) (if (regexp-match? #rx"^\\\\[*]\\\\[*]" m) ".*" "[^/]*")))
                          "$")))
(define (tree-files top)
  (define dir (build-path root top))
  (if (directory-exists? dir)
      (for/list ([p (in-directory dir (lambda (d) (not (member (path->string (file-name-from-path d)) '("compiled" ".git")))))])
        (path->string (find-relative-path (simple-form-path root) (simple-form-path p))))
      '()))

;; Does a path as the docs write it name something in the tree? `rackmac/pasteboard` is a module (.rkt),
;; `rackmac/ext/` a folder, `tests/*.rkt` a glob that must match a file, `rackmac/x.rkt:12` a line in a file.
(define (resolves? p0)
  (define p (regexp-replace #px":[0-9]+(?:[-:][0-9]+)*$" p0 ""))
  (define (exists? q) (or (file-exists? (build-path root q)) (directory-exists? (build-path root q))))
  (cond
    [(regexp-match? #rx"[*]" p)
     (define top (car (string-split p "/")))
     (define rx (glob->regexp (regexp-replace #rx"/$" p "")))
     (for/or ([f (in-list (tree-files top))]) (regexp-match? rx f))]
    [else (or (exists? p) (exists? (string-append p ".rkt"))
              (and (not (regexp-match? #rx"[.]" p)) (exists? (string-append p "/main.rkt"))))]))

;; Paths worth checking in a backticked span: each word that starts rackmac/, tests/, tools/, docs/, .github/ or a
;; sibling library's folder (rackmac-markdown/) and holds no
;; placeholder (<file>) and no build output (compiled/, which a fresh checkout does not have).
(define (span-paths span)
  (for/list ([w (in-list (string-split span))]
             #:when (regexp-match? #rx"^(rackmac|tests|tools|docs|[.]github|rackmac-[a-z]+)/" w)
             #:unless (regexp-match? #rx"[<>]|/compiled/" w))
    (regexp-replace #rx"[,;)]+$" w "")))

(define (backticked-paths doc)
  (remove-duplicates
   (for*/list ([l (in-list (prose-lines (checked-lines doc)))]
               [m (in-list (regexp-match* #rx"`([^`]+)`" l #:match-select cadr))]
               [p (in-list (span-paths m))])
     p)))

;; Module paths in the require forms of a Racket block: symbols such as rackmac/ext/library/api.
(define (block-forms text)
  (define body (regexp-replace* #px"(?m:^#lang[^\n]*$)" text ""))
  (with-handlers ([exn:fail:read? (lambda (e) (fail (format "a Racket block does not read: ~a\n~a" (exn-message e) text)) '())])
    (for/list ([f (in-port read (open-input-string body))]) f)))
(define (require-specs forms)
  (define out '())
  (let walk ([x forms])
    (when (pair? x)
      (cond [(eq? (car x) 'require)
             (let each ([y (cdr x)])
               (cond [(symbol? y) (when (regexp-match? #rx"^rackmac" (symbol->string y)) (set! out (cons y out)))]
                     [(pair? y) (each (car y)) (each (cdr y))]))]
            [(memq (car x) '(quote quasiquote)) (void)]
            [else (walk (car x)) (walk (cdr x))])))
  (reverse out))
;; A module, not a folder: rackmac/x/y is rackmac/x/y.rkt; a bare collection (rackmac-markdown) is its main.rkt.
(define (module-resolves? sym)
  (define s (symbol->string sym))
  (if (regexp-match? #rx"/" s)
      (file-exists? (build-path root (string-append s ".rkt")))
      (file-exists? (build-path root s "main.rkt"))))

;; ---- 1. paths --------------------------------------------------------------------------------------------------------

(for ([doc (in-list docs)])
  (define lines (checked-lines doc))
  (test-case (format "~a: every module in a Racket block's require is in the tree" doc)
    (for* ([b (in-list (fenced-blocks lines))] #:when (equal? (car b) "racket")
           [s (in-list (require-specs (block-forms (cadr b))))])
      (check-true (module-resolves? s) (format "~a requires ~a, which names no module in the tree" doc s))))
  (test-case (format "~a: every rackmac/, tests/ and tools/ path in backticks is in the tree" doc)
    (for ([p (in-list (backticked-paths doc))]
          #:unless (for/or ([a (in-list allowed)]) (and (equal? (car a) doc) (equal? (cadr a) p))))
      (check-true (resolves? p) (format "~a names `~a`, which is not in the tree (moved? fix the doc)" doc p)))))

(test-case "the allow-list names only paths that are really missing"
  (for ([a (in-list allowed)])
    (check-false (resolves? (cadr a)) (format "~a: ~a is in the tree now; take it off `allowed`" (car a) (cadr a)))))

;; ---- 2. the README's examples load as a person's extension ---------------------------------------------------------

(define-runtime-path rackmac-collection "..")
(current-library-collection-paths (cons rackmac-collection (current-library-collection-paths)))

(define examples
  (for/list ([b (in-list (fenced-blocks (file->lines (build-path root "README.md"))))]
             #:when (and (equal? (car b) "racket") (regexp-match? #rx"^#lang " (cadr b))))
    (cadr b)))

(test-case "the README's #lang examples load and unload as a person's extension, with nothing in the Activity log"
  (check-true (>= (length examples) 3) "the README's examples are found")
  (define builtins (load-builtin-extensions!))
  (define said '())
  (define (listen s) (set! said (cons s said)))
  (add-hook! 'echo listen)
  (define dir (build-path (config-dir) "ext"))
  (make-directory* dir)
  (for ([text (in-list examples)] [i (in-naturals 1)])
    (define p (build-path dir (format "readme-example-~a.rkt" i)))
    (display-to-file text p #:exists 'replace)
    (set! said '())
    (define e (load-extension! p))
    (check-true (and e #t) (format "README example ~a loads:\n~a\n~a" i text said))
    (when e (unload-extension! e))
    (check-equal? said '() (format "README example ~a: the Activity log stays quiet" i)))
  (remove-hook! 'echo listen)
  (for-each unload-extension! (reverse builtins)))
