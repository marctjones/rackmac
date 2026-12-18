#lang racket/base
;; Wave 3 removed the old editor (Racket's built-in text% and the classes around it). This test keeps it removed.
;; "Done" means none of it in code; a comment that explains history may still name it (owner, 2026-12-17), so
;; each module is READ AS SYNTAX: the reader drops ; comments, #| |# blocks and #; datum comments, and what is
;; left is what runs. (platform-lint-test cuts lines at a ;; this test asks the reader instead.)
;;
;; Three checks, each on every Racket source of the app, its libraries, tools/ and tests/:
;;  1. No identifier, keyword or (in the app and tools) string naming text%, editor-canvas%, snip%
;;     (string-snip%, ...), style-delta% or style-list%. In tests/, strings may still say text% in a message.
;;  2. No `--text%` flag and no RACKMAC_TEXT_ENGINE, in a symbol or a string, anywhere.
;;  3. No `send` of a method only text% has, unless some class of ours defines that name. The receiver's type
;;     is not known to a reader, so the rule is by name: text%'s methods, minus those any other racket/gui class
;;     also has (show, get-dc, refresh ...), minus those our own classes define (buffer% and the documents define
;;     insert, undo, get-text ... for the engine). `is-modified?` and `set-modified` are the two names a tab
;;     keeps: it asks its document (wave 3, K).
;; The scan is shown to work at the end: it must fail a module that does `(new text%)` and pass one whose
;; comments say it. It does not read docs/ (their history stays) or this file.
(require rackunit racket/file racket/list racket/path racket/string racket/set racket/runtime-path racket/class)

(define-runtime-path root "..")
(define self (simple-form-path (build-path root "tests" "textpct-lint-test.rkt")))

;; ---- what is banned -----------------------------------------------------------------------------

;; The done command's pattern, 1.
(define banned-rx #rx"text%|editor-canvas%|snip%|style-delta%|style-list%")
;; The done command's pattern, 2.
(define flag-rx #rx"--text%|RACKMAC_TEXT_ENGINE")

;; The two text% methods a tab keeps (K): they ask the document. Both are also defined by buffer%, so rule 3
;; would pass them anyway; naming them here says why.
(define kept-methods '(is-modified? set-modified))

;; ---- reading a module as syntax -----------------------------------------------------------------

;; What one module holds that matters here. Lines are 1-based, #f when the syntax has no position.
;;  atoms: (list line kind text) for each symbol, keyword or string, kind 'name or 'string
;;  sends: (list line method-name) for each (send o m ...), (send/apply ...), (send* o (m ...) ...), (dynamic-send o 'm)
;;  defs:  the method names the module's classes and interfaces define
(struct info (atoms sends defs))

(define define-heads
  '(define/public define/override define/augment define/pubment define/overment define/augride
    define/public-final define/override-final define/augment-final define/private))
(define declare-heads '(public override augment pubment overment augride public-final override-final augment-final private))

(define (ident stx) (let ([e (syntax-e stx)]) (and (symbol? e) e)))

;; The name a declaration binds: `name`, `(name args ...)` or `[name external]`.
(define (declared-name stx)
  (or (ident stx)
      (let ([e (syntax-e stx)]) (and (pair? e) (ident (car e))))))   ; (name . _) is a pair, not a list

(define (read-info in name)
  (define atoms '())
  (define sends '())
  (define defs '())
  (define (send! stx m) (set! sends (cons (list (syntax-line stx) m) sends)))
  (define (form! stx l)
    (define head (ident (car l)))
    (define n (length l))
    (cond
      [(and (memq head '(send send/apply send/keyword-apply)) (>= n 3))
       (define m (ident (caddr l)))
       (when m (send! (caddr l) m))]
      [(and (eq? head 'send*) (>= n 3))
       (for ([clause (in-list (cddr l))])
         (define c (syntax->list clause))
         (when (and c (pair? c) (ident (car c))) (send! (car c) (ident (car c)))))]
      [(and (eq? head 'dynamic-send) (>= n 3))
       (define q (syntax->list (caddr l)))
       (when (and q (= (length q) 2) (eq? (ident (car q)) 'quote) (ident (cadr q)))
         (send! (cadr q) (ident (cadr q))))]
      [(and (memq head define-heads) (>= n 2))
       (define d (declared-name (cadr l)))
       (when d (set! defs (cons d defs)))]
      [(memq head declare-heads)
       (for ([x (in-list (cdr l))]) (define d (declared-name x)) (when d (set! defs (cons d defs))))]
      [(and (eq? head 'interface) (>= n 2))
       (for ([x (in-list (cddr l))]) (define d (declared-name x)) (when d (set! defs (cons d defs))))]))
  (define (walk stx)
    (define e (syntax-e stx))
    (cond
      [(symbol? e) (set! atoms (cons (list (syntax-line stx) 'name (symbol->string e)) atoms))]
      [(keyword? e) (set! atoms (cons (list (syntax-line stx) 'name (keyword->string e)) atoms))]
      [(string? e) (set! atoms (cons (list (syntax-line stx) 'string e) atoms))]
      [(pair? e)
       (define l (syntax->list stx))
       (when (and l (ident (car l))) (form! stx l))
       (let loop ([e e])
         (cond [(pair? e) (walk (car e)) (loop (cdr e))]
               [(syntax? e) (walk e)]
               [else (void)]))]
      [(vector? e) (for ([x (in-vector e)]) (walk x))]
      [(box? e) (walk (unbox e))]
      [(hash? e) (for ([(k v) (in-hash e)]) (walk k) (walk v))]
      [(prefab-struct-key e) (for ([x (in-list (cdr (vector->list (struct->vector e))))]) (walk x))]
      [else (void)]))
  (parameterize ([read-accept-reader #t] [read-accept-lang #t])
    (port-count-lines! in)
    (let loop ()
      (define stx (read-syntax name in))
      (unless (eof-object? stx) (walk stx) (loop))))
  (info (reverse atoms) (reverse sends) defs))

;; ---- the files ----------------------------------------------------------------------------------

(define app-dirs '("rackmac" "rackmac-text" "rackmac-markdown" "rackmac-docx" "rackmac-lens" "tools"))

(define (rkt-files dir)
  (for/list ([p (in-directory (build-path root dir)
                              (lambda (d) (not (equal? (path->string (file-name-from-path d)) "compiled"))))]
             #:when (and (file-exists? p) (regexp-match? #rx"[.]rkt$" (path->string p))))
    (simple-form-path p)))

(define (relative p) (path->string (find-relative-path (simple-form-path root) (simple-form-path p))))

(define app-files
  (sort (append (append-map rkt-files app-dirs) (list (simple-form-path (build-path root "main.rkt"))))
        string<? #:key path->string))
(define test-files
  (sort (filter (lambda (p) (not (equal? p self))) (rkt-files "tests")) string<? #:key path->string))

(define (info-of p) (call-with-input-file p (lambda (in) (read-info in (relative p)))))

;; Each module's info, read once.
(define app-infos (for/list ([p (in-list app-files)]) (cons (relative p) (info-of p))))
(define test-infos (for/list ([p (in-list test-files)]) (cons (relative p) (info-of p))))

;; ---- the checks ---------------------------------------------------------------------------------

;; (list module line what) for each use of a banned name, or #f for none. `strings?`: do strings count.
(define (banned-hits mod i strings?)
  (for/list ([a (in-list (info-atoms i))]
             #:when (and (or strings? (eq? (cadr a) 'name))
                         (regexp-match? banned-rx (caddr a))))
    (list mod (car a) (caddr a))))

(define (flag-hits mod i)
  (for/list ([a (in-list (info-atoms i))] #:when (regexp-match? flag-rx (caddr a)))
    (list mod (car a) (caddr a))))

;; The methods text% has and no other racket/gui class has. Loaded when first asked: only the class
;; descriptions are read, nothing is opened on the screen.
(define text%-only-methods
  (let ([cache #f])
    (lambda ()
      (or cache
          (let ()
            (define gui 'racket/gui/base)
            (dynamic-require gui (void)) ; declare it, so module->exports can see it
            (define-values (vars stxs) (module->exports gui))
            (define (get n) (dynamic-require gui n (lambda () #f)))
            (define names (for*/list ([phase (in-list (append vars stxs))] [e (in-list (cdr phase))]) (car e)))
            (define draw 'racket/draw)           ; bitmap%, dc<%>, ... (racket/gui re-exports them)
            (dynamic-require draw (void))
            (define-values (dvars dstxs) (module->exports draw))
            (define (get-draw n) (dynamic-require draw n (lambda () #f)))
            (define draw-names (for*/list ([phase (in-list (append dvars dstxs))] [e (in-list (cdr phase))]) (car e)))
            (define (methods-of c) (interface->method-names (if (class? c) (class->interface c) c)))
            (define text-methods (list->set (methods-of (get 'text%))))
            ;; every other class and interface of racket/gui/base, the editor family aside: its methods may
            ;; be sent to something that is not a text%
            (define others
              (for/fold ([s (set)])
                        ([n (in-list names)]
                         #:when (let ([v (get n)]) (or (class? v) (interface? v)))
                         #:unless (regexp-match? #rx"snip|editor|^text|pasteboard|style|keymap" (symbol->string n)))
                (set-union s (list->set (methods-of (get n))))))
            (define draw-others
              (for/fold ([s (set)])
                        ([n (in-list draw-names)]
                         #:when (let ([v (get-draw n)]) (or (class? v) (interface? v))))
                (set-union s (list->set (methods-of (get-draw n))))))
            (set! cache (set-subtract text-methods others draw-others (list->set kept-methods)))
            cache)))))

;; The method names some class of ours defines, over a list of (module . info).
(define (defined-by infos)
  (for*/fold ([s (set)]) ([p (in-list infos)] [d (in-list (info-defs (cdr p)))]) (set-add s d)))

;; (list module line method) for each send of a text%-only method that none of `defined` defines.
(define (send-hits mod i defined)
  (define only (text%-only-methods))
  (for/list ([s (in-list (info-sends i))]
             #:when (and (set-member? only (cadr s)) (not (set-member? defined (cadr s)))))
    (list mod (car s) (symbol->string (cadr s)))))

(define app-defined (defined-by app-infos))
(define all-defined (set-union app-defined (defined-by test-infos)))

(define (dedupe hits) (remove-duplicates hits))

(define (report hits)
  (string-join (for/list ([h (in-list (sort hits < #:key cadr))]) (format "  ~a:~a  ~a" (car h) (or (cadr h) "?") (caddr h)))
               "\n"))

(define (report-by-module hits)
  (string-join
   (for/list ([m (in-list (sort (remove-duplicates (map car hits)) string<?))])
     (format "  ~a:\n~a" m
             (string-join (for/list ([h (in-list (filter (lambda (h) (equal? (car h) m)) hits))])
                            (format "    line ~a  ~a" (or (cadr h) "?") (caddr h)))
                          "\n")))
   "\n"))

(define (check-no-hits what advice hits)
  (let ([hits (remove-duplicates hits)])
    (unless (null? hits)
      (fail (string-append what " (" (number->string (length hits)) "). " advice "\n" (report-by-module hits))))))

(test-case "no text% family class in the app, its libraries or the tools (code, strings included)"
  (check-no-hits
   "The old editor's classes are back in code"
   "A comment may name text%; code may not. Use the text engine (rackmac-text/) and the seam in buffer-api.rkt."
   (append (append-map (lambda (p) (banned-hits (car p) (cdr p) #t)) app-infos)
           ;; tests: a message may say text%, an identifier may not
           (append-map (lambda (p) (banned-hits (car p) (cdr p) #f)) test-infos))))

(test-case "no --text% flag and no RACKMAC_TEXT_ENGINE anywhere"
  (check-no-hits
   "The engine switch is gone (wave 3, K; L0)"
   "Take the flag or the variable out."
   (append (append-map (lambda (p) (flag-hits (car p) (cdr p))) app-infos)
           (append-map (lambda (p) (flag-hits (car p) (cdr p))) test-infos))))

(test-case "no send of a method only text% has, unless a class of ours defines it"
  (check-no-hits
   "A message only the old editor understood is sent"
   (format "Nothing defines it any more; go through the engine or the seam. A tab keeps ~a." kept-methods)
   (append (append-map (lambda (p) (send-hits (car p) (cdr p) app-defined)) app-infos)
           (append-map (lambda (p) (send-hits (car p) (cdr p) all-defined)) test-infos))))

;; ---- the scan itself ----------------------------------------------------------------------------

(define (scan-text src #:strings? [strings? #t])
  (define i (read-info (open-input-string src) "scratch.rkt"))
  (list (banned-hits "scratch.rkt" i strings?)
        (flag-hits "scratch.rkt" i)
        (send-hits "scratch.rkt" i (defined-by (list (cons "scratch.rkt" i))))))

(test-case "the scan fails a module that does what is banned"
  (define (hits src #:strings? [s #t]) (scan-text src #:strings? s))
  (check-equal? (length (car (hits "#lang racket/base\n(require racket/gui/base)\n(define t (new text%))"))) 1 "(new text%)")
  (check-equal? (length (car (hits "#lang racket/base\n(define c editor-canvas%) (define s string-snip%)"))) 2 "the family")
  (check-equal? (length (car (hits "#lang racket/base\n(define d (make-object style-delta%)) (new style-list%)"))) 2 "styles")
  (check-equal? (length (car (hits "#lang racket/base\n(define-syntax-rule (text%-mark x) x)"))) 1 "inside a longer name")
  (check-equal? (length (car (hits "#lang racket/base\n(define s \"text% tabs\")"))) 1 "a string in the app")
  (check-equal? (length (cadr (hits "#lang racket/base\n(define a '(\"--text%\"))"))) 1 "the flag")
  (check-equal? (length (cadr (hits "#lang racket/base\n(getenv \"RACKMAC_TEXT_ENGINE\")"))) 1 "the variable")
  (check-equal? (length (caddr (hits "#lang racket/base\n(require racket/class)\n(send t get-start-position)"))) 1 "a text% method")
  (check-equal? (length (caddr (hits "#lang racket/base\n(require racket/class)\n(send* t (insert \"a\") (undo))"))) 2 "send*")
  (check-equal? (length (caddr (hits "#lang racket/base\n(require racket/class)\n(dynamic-send t 'get-text)"))) 1 "dynamic-send"))

(test-case "the scan passes what is allowed"
  (check-equal? (scan-text (string-append
                            "#lang racket/base\n(require racket/class)\n"
                            ";; text% is gone (wave 3)\n"
                            "#| a block that says text% and editor-canvas% |#\n"
                            "#;(new style-delta%)\n"
                            "(send tab is-modified?)\n(send tab set-modified #f)\n(send frame show #t)\n"
                            "(define c% (class object% (super-new) (define/public (get-text) \"\")))\n"
                            "(send (new c%) get-text)\n"))
                '(() () ())
                "comments, the two kept names, a method of ours")
  (check-equal? (car (scan-text "#lang racket/base\n(define s \"text% tabs\")" #:strings? #f)) '()
                "a message string in a test"))

(test-case "the scan reads the app: it finds the modules and their classes"
  (check-true (> (length app-files) 100) "the source walk found the app's modules")
  (check-true (> (length test-files) 100) "the source walk found the tests")
  (check-true (set-member? app-defined 'get-start-position) "a document defines get-start-position, so a send of it is not text%'s")
  (check-true (set-member? (text%-only-methods) 'get-start-position) "text%'s own methods are known")
  (check-false (set-member? (text%-only-methods) 'show) "a method other racket/gui classes have is not")
  (check-false (set-member? (text%-only-methods) 'is-modified?) "the kept names are not checked"))
