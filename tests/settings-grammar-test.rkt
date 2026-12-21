#lang racket/base
;; The `#lang rackmac/settings` grammar (rackmac/settings/grammar.rkt; #916, old text-first surfaces design
;; §2, §3.1): entries with positions, which comments go with an entry, problems that never stop the
;; parse, a file that cannot be read whole, and the lens laws on generated files (rackmac-lens):
;; parsing is deterministic, setting a value to itself changes no character, a patch then a parse is
;; the intended edit, and a patch touches only what it names, so a person's comments survive.
(require rackunit racket/list racket/string
         "../rackmac/settings/grammar.rkt" "../rackmac/patch.rkt" "../rackmac-lens/main.rkt")

(define sample
  (string-append "#lang rackmac/settings\n;; head\n\n;; Court filings.\n(pdf-paper-size letter)\n"
                 "(wrap-width 72) ; narrow\n#;(off 1)\n(theme 'dark)\n(bad)\n\n;; tail\n"))
(define p (parse-settings sample))
(define (slice t s e) (substring t s e))
(define (view-of p) (for/list ([e (parsed-entries p)]) (cons (entry-name e) (entry-value e))))

(test-case "entries, values never evaluated, positions into the text"
  (check-equal? (view-of p) '((pdf-paper-size . letter) (wrap-width . 72) (theme . dark)))
  (define w (parsed-entry p 'wrap-width))
  (check-equal? (slice sample (entry-start w) (entry-end w)) "(wrap-width 72)")
  (check-equal? (slice sample (entry-value-start w) (entry-value-end w)) "72")
  (check-equal? (parsed-ref p 'theme) 'dark "'x is read as x")
  (check-equal? (parsed-ref p 'missing 'none) 'none)
  (check-true (parsed-ok? p)))

(test-case "a comment above an entry, or after it on its line, goes with it; others stay with the file"
  (define (attached name) (let ([e (parsed-entry p name)]) (slice sample (entry-attached-start e) (entry-attached-end e))))
  (check-equal? (attached 'pdf-paper-size) ";; Court filings.\n(pdf-paper-size letter)")
  (check-equal? (attached 'wrap-width) "(wrap-width 72) ; narrow")
  (check-equal? (attached 'theme) "(theme 'dark)" "a #; datum above is a switched-off entry, not a comment"))

(test-case "problems name their place and never stop the parse"
  (check-equal? (map problem-message (parsed-problems p))
                '("a setting is (name value): a name and one value in parentheses"))
  (define bad (parse-settings "#lang racket\n(a 1)\n"))
  (check-regexp-match #rx"first line should be #lang rackmac/settings" (problem-message (car (parsed-problems bad))))
  (check-equal? (view-of bad) '((a . 1)))
  (define dup (parse-settings "#lang rackmac/settings\n(a 1)\n(a 2)\n"))
  (check-equal? (parsed-ref dup 'a) 2 "the last one counts")
  (check-regexp-match #rx"set again" (problem-message (car (parsed-problems dup)))))

(test-case "a file that cannot be read whole is not ok, and says where"
  (define t "#lang rackmac/settings\n(a 1)\n(b \"unfinished\n")
  (define q (parse-settings t))
  (check-false (parsed-ok? q))
  (check-equal? (view-of q) '((a . 1)) "what came before is still read")
  (check-regexp-match #rx"could not be read" (problem-message (last (parsed-problems q)))))

(test-case "patches: set in place, the same value writes nothing, add after the last, remove with its comments"
  (check-equal? (apply-edits sample (set-value-edits p 'wrap-width 80))
                (string-replace sample "(wrap-width 72)" "(wrap-width 80)"))
  (check-equal? (set-value-edits p 'wrap-width 72) '())
  (check-equal? (apply-edits sample (set-value-edits p 'name "Pat \"PL\" Lee"))
                (string-replace sample "(theme 'dark)" "(theme 'dark)\n(name \"Pat \\\"PL\\\" Lee\")"))
  (check-equal? (apply-edits sample (remove-entry-edits p 'pdf-paper-size))
                (string-replace sample ";; Court filings.\n(pdf-paper-size letter)\n" ""))
  (check-equal? (apply-edits "" (add-entry-edits (parse-settings "") 'a 1))
                (string-append settings-file-header "(a 1)\n") "an empty file gets the header"))

;; ---- the lens laws on generated files ---------------------------------------------------------

(define pool '(alpha beta gamma delta epsilon zeta eta theta))
(define (random-value rng)
  (case (random 6 rng)
    [(0) (- (random 200 rng) 100)]
    [(1) (list-ref '("Letter" "A4" "Pat \"PL\" Lee" "back\\slash" "naïve café" "") (random 6 rng))]
    [(2) (zero? (random 2 rng))]
    [(3) (list-ref '(dark light system automatic) (random 4 rng))]
    [(4) (list (random 9 rng) 'x "y")]
    [else 2.5]))

(define (random-file rng)
  (define names (take (shuffle pool) (random (add1 (length pool)) rng)))
  (define out (open-output-string))
  (write-string "#lang rackmac/settings\n" out)
  (when (zero? (random 2 rng)) (write-string ";; Rackmac's settings, by hand.\n\n" out))
  (for ([n (in-list names)] [k (in-naturals)])
    (when (zero? (random 3 rng)) (write-string "\n" out))
    (when (zero? (random 4 rng)) (fprintf out ";; free ~a\n\n" k))
    (when (zero? (random 3 rng)) (fprintf out ";; about ~a\n" n))
    (when (zero? (random 6 rng)) (fprintf out "#| block ~a |#\n" k))
    (when (zero? (random 6 rng)) (fprintf out "#;(off-~a 1)\n" k))
    (fprintf out "(~a ~s)" n (random-value rng))
    (when (zero? (random 3 rng)) (fprintf out " ; trailing ~a" k))
    (write-string "\n" out))
  (when (zero? (random 2 rng)) (write-string "\n;; the end\n" out))
  (get-output-string out))

(define (get s) (view-of (parse-settings s)))
(define (patch-for s e)
  (define q (parse-settings s))
  (case (car e)
    [(set) (set-value-edits q (cadr e) (caddr e))]
    [(add) (add-entry-edits q (cadr e) (caddr e))]
    [(remove) (remove-entry-edits q (cadr e))]))
(define (put s e) (apply-edits s (patch-for s e)))
(define (expect v e)
  (case (car e)
    [(set) (for/list ([n+v (in-list v)]) (if (eq? (car n+v) (cadr e)) (cons (car n+v) (caddr e)) n+v))]
    [(add) (append v (list (cons (cadr e) (caddr e))))]
    [(remove) (filter (lambda (n+v) (not (eq? (car n+v) (cadr e)))) v)]))
(define (random-edit rng v)
  (define present (map car v))
  (define absent (filter (lambda (n) (not (memq n present))) pool))
  (case (random 3 rng)
    [(0) (if (pair? v) (list 'set (car (list-ref v (random (length v) rng))) (random-value rng)) (list 'add 'alpha 1))]
    [(1) (if (pair? absent) (list 'add (list-ref absent (random (length absent) rng)) (random-value rng)) (list 'set (caar v) 0))]
    [else (if (pair? v) (list 'remove (car (list-ref v (random (length v) rng)))) (list 'add 'beta "b"))]))
(define (identity v) (if (pair? v) (list 'set (caar v) (cdar v)) (list 'remove 'no-such-setting)))

;; Comments, as the text slices of every ; line comment and #| |# block (none occur in generated values).
(define (comments s) (sort (regexp-match* #px";[^\n]*|#\\|[^|]*\\|#" s) string<?))
(define (untouched s s2 e)
  (define q (parse-settings s))
  (case (car e)
    [(set)
     (define en (parsed-entry q (cadr e)))
     (define tail (- (string-length s) (entry-value-end en)))
     (and (string=? (substring s 0 (entry-value-start en)) (substring s2 0 (entry-value-start en)))
          (string=? (substring s (entry-value-end en)) (substring s2 (- (string-length s2) tail))))]
    [(add) (equal? (comments s) (comments s2))]
    [(remove)
     (define en (parsed-entry q (cadr e)))
     (define gone (comments (substring s (entry-attached-start en) (entry-attached-end en))))
     (equal? (comments s2) (sort (remove* gone (comments s)) string<?))]))

(define runs (or (let ([v (getenv "RACKMAC_SETTINGS_RUNS")]) (and v (string->number v))) 1000))

(test-case "the lens laws hold on generated settings files"
  (define failures
    (lens-law-failures #:seed 2026 #:runs runs #:steps 8
                       #:source random-file #:edit random-edit #:get get #:put put #:expect expect
                       #:identity identity #:untouched untouched))
  (for ([f (in-list failures)]) (displayln (lens-failure->string f)))
  (check-equal? (map lens-failure-law failures) '()))

;; ---- the #lang itself ---------------------------------------------------------------------------

(require racket/file racket/runtime-path)
(define-runtime-path checkout "..")
(test-case "#lang rackmac/settings: a module of its data; a bad entry is a syntax error at its line"
  (define dir (make-temporary-file "rackmac-lang-settings~a" 'directory))
  (define good (build-path dir "settings.rkt"))
  (display-to-file "#lang rackmac/settings\n;; a comment\n(wrap-width 72)\n(editor-theme 'dark)\n" good)
  (parameterize ([current-library-collection-paths (cons (simplify-path checkout) (current-library-collection-paths))]
                 [current-namespace (make-base-namespace)])
    (check-equal? (dynamic-require good 'settings) '((wrap-width . 72) (editor-theme . dark)))
    (define bad (build-path dir "bad.rkt"))
    (display-to-file "#lang rackmac/settings\n(wrap-width 72)\n(wrap-width 72 73)\n" bad)
    (check-exn (lambda (e) (and (exn:fail:syntax? e) (regexp-match? #rx"bad[.]rkt:3:0" (exn-message e))))
               (lambda () (dynamic-require bad 'settings)))))

;; comment-spans is a scanner of its own (racket-lexer cost some 150 ms at every launch); it must find exactly the
;; spans racket-lexer marks 'comment, on texts built from the pieces that can hold or hide a `;` or `#|`.
(require (only-in (submod "../rackmac/settings/grammar.rkt" for-tests) comment-spans)
         syntax-color/racket-lexer)
(define (lexer-comment-spans text body-start)
  (define in (open-input-string text))
  (port-count-lines! in)
  (let loop ([acc '()])
    (define-values (lexeme type paren start end)
      (with-handlers ([exn:fail? (lambda (x) (values eof 'eof #f #f #f))]) (racket-lexer in)))
    (cond
      [(eof-object? lexeme) (reverse acc)]
      [(and (eq? type 'comment) start (>= (sub1 start) body-start)) (loop (cons (cons (sub1 start) (sub1 end)) acc))]
      [else (loop acc)])))
(define pieces
  '("(a 1)" " " "\n" "; c" ";; two" "#| b |#" "#| a #| nested |# b |#" "\"s;t\"" "\"q\\\"; x\"" "#\\;" "#\\\""
    "#\\|" "|a;b|" "#;(x 1)" "'sym" "#\"by;te\"" "(x \"#|\")" "#t" "3.5" "(w #\\a)" "x\\;y"))
(test-case "comment-spans finds what racket-lexer marks as comments"
  (check-equal? (comment-spans sample 0) (lexer-comment-spans sample 0))
  (random-seed 617)
  (for ([k (in-range 2000)])
    ;; whitespace between pieces, as between a file's data: two literals run together (#t#\;) are a read error,
    ;; where the two need not agree
    (define text (apply string-append (for/list ([i (in-range (random 12))])
                                        (string-append (list-ref pieces (random (length pieces)))
                                                       (if (zero? (random 2)) " " "\n")))))
    (define from (random (add1 (string-length text))))
    (check-equal? (comment-spans text from) (lexer-comment-spans text from) text)))
