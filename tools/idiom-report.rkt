#lang racket/base
;; Idiomatic Racket, reported (not yet gating): `raco review` (github.com/Bogdanp/racket-review) over every module of
;; the tree, compared with tools/review-baseline.rktd.
;;
;;   racket tools/idiom-report.rkt [--write-baseline] [--summary FILE.md]
;;
;; review's lines are "FILE:LINE:COL:warning|error:MESSAGE". Each is counted under its file and its kind (the message
;; with quoted names taken out, so "identifier 'x' is never used" and "identifier 'y' is never used" are one kind).
;; The report prints the totals by kind, and every (file, kind) whose count is above the baseline: new findings in
;; code that changed. --write-baseline records the current counts. Exits 0 either way; it becomes a gate once the
;; baseline is worked down (the owner's call).
;;
;; Known false positives in review 2026-12: "provided but not defined" for names a module re-exports or makes with
;; struct-out and define-values; "potentially unused require" for a require kept for its effect or its instance.
(require racket/cmdline racket/file racket/list racket/path racket/port racket/pretty racket/runtime-path
         racket/string racket/system)

(define-runtime-path here ".")
(define tree (simplify-path (build-path here 'up)))
(define baseline-file (build-path tree "tools" "review-baseline.rktd"))
(define write? #f)
(define summary-file (getenv "GITHUB_STEP_SUMMARY"))
(command-line
 #:once-each
 [("--write-baseline") "Record the current counts as the baseline" (set! write? #t)]
 [("--summary") f "Append a Markdown report here (default: $GITHUB_STEP_SUMMARY)" (set! summary-file f)])

(define (modules)
  (sort
   (for*/list ([top (in-list '("rackmac" "rackmac-text" "rackmac-markdown"))]
               [p (in-directory (build-path tree top) (lambda (d) (not (equal? (file-name-from-path d) (string->path "compiled")))))]
               #:when (equal? (path-get-extension p) #".rkt"))
     (path->string (find-relative-path tree p)))
   string<?))

(define raco   ; the raco beside this racket, else the one on PATH
  (or (let-values ([(dir name d?) (split-path (find-system-path 'exec-file))])
        (and (path? dir) (for/first ([n (in-list '("raco" "raco.exe"))] #:when (file-exists? (build-path dir n)))
                           (build-path dir n))))
      (find-executable-path "raco")))

(define output
  (parameterize ([current-directory tree])
    (with-output-to-string
      (lambda () (apply system* raco "review" (modules))))))

(define (kind-of msg) (regexp-replace* #rx"'[^']*'" msg "'_'"))
(define counts (make-hash))   ; (cons file kind) -> n
(for ([line (in-list (string-split output "\n"))])
  (define m (regexp-match #px"^(.*?):[0-9]+:[0-9]+:(warning|error):(.*)$" line))
  (when m
    (define file (path->string (find-relative-path tree (simplify-path (path->complete-path (cadr m) tree)))))
    (hash-update! counts (cons file (string-append (caddr m) ": " (kind-of (cadddr m)))) add1 0)))

(define baseline
  (if (file-exists? baseline-file)
      (for/hash ([e (in-list (call-with-input-file baseline-file read))]) (values (cons (car e) (cadr e)) (caddr e)))
      (hash)))

(define (by-kind h)
  (define t (make-hash))
  (for ([(k n) (in-hash h)]) (hash-update! t (cdr k) (lambda (x) (+ x n)) 0))
  (sort (hash->list t) > #:key cdr))
(define total (for/sum ([n (in-hash-values counts)]) n))
(define base-total (for/sum ([n (in-hash-values baseline)]) n))
(define new
  (sort (for/list ([(k n) (in-hash counts)] #:when (> n (hash-ref baseline k 0))) (list (car k) (cdr k) (- n (hash-ref baseline k 0))))
        string<? #:key car))

(printf "raco review: ~a findings (baseline ~a) in ~a modules\n" total base-total (length (modules)))
(for ([kv (in-list (by-kind counts))]) (printf "  ~a  ~a\n" (cdr kv) (car kv)))
(if (null? new)
    (printf "No (file, kind) above the baseline.\n")
    (begin (printf "Above the baseline:\n")
           (for ([x (in-list new)]) (printf "  +~a ~a: ~a\n" (caddr x) (car x) (cadr x)))))

(when write?
  (with-output-to-file baseline-file #:exists 'truncate
    (lambda ()
      (printf ";; raco review's counts by (file kind), the baseline for tools/idiom-report.rkt. Regenerate with\n")
      (printf ";; `racket tools/idiom-report.rkt --write-baseline` after fixing findings, never to hide new ones.\n")
      (pretty-write (sort (for/list ([(k n) (in-hash counts)]) (list (car k) (cdr k) n))
                          (lambda (a b) (or (string<? (car a) (car b))
                                            (and (string=? (car a) (car b)) (string<? (cadr a) (cadr b)))))))))
  (printf "Wrote ~a\n" baseline-file))

(when (and summary-file (not (string=? summary-file "")))
  (with-output-to-file summary-file #:exists 'append
    (lambda ()
      (printf "### Idiomatic Racket: raco review (reported, not gating)\n\n~a findings; baseline ~a.\n\n" total base-total)
      (printf "| Kind | Count |\n|---|---:|\n")
      (for ([kv (in-list (by-kind counts))] [i (in-range 15)]) (printf "| ~a | ~a |\n" (car kv) (cdr kv)))
      (newline)
      (if (null? new)
          (printf "No file has more of a kind than the baseline.\n\n")
          (begin (printf "**Above the baseline** (new in changed code):\n\n")
                 (for ([x (in-list new)]) (printf "- `~a`: +~a ~a\n" (car x) (caddr x) (cadr x)))
                 (newline))))))
