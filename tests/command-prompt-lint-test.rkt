#lang racket/base
;; R4 (docs/PLAN-2026-12-18-BEYOND-EMACS.md §1): commands that open a prompt from inside their body,
;; instead of declaring what they ask for (docs/COMMAND-ARGS-DESIGN.md). A command counts when its
;; `define-command` body calls `pick`, `get-text-from-user`, `get-file` or `get-choices-from-user`,
;; directly or through a definition at the top level of the same module, followed transitively (a
;; helper `ask-library-name`, a parameter `ask-comment-text` whose default calls the prompt).
;;
;; It reads every .rkt file under rackmac/ (ext/ included) with `read-syntax`, under the module-reading
;; parameterization, and walks the forms: nothing is expanded, so it is fast and needs no compiled code.
;;
;; What it cannot see, so the list is honest about what it counts:
;; - a prompt reached through another module's function or parameter (`commands.rkt`'s Find in the
;;   list is seen, because its prompt parameter is in the same file; a helper in another module is not);
;; - a local definition inside a body that shadows a top-level name;
;; - palette-pick and cheat-sheet-pick (they are the palette), message boxes and the Save panel.
;;
;; The allow-list below is today's list, which is ARGS-SWEEP's work. A command that is not on it
;; fails the test; so does an entry that is gone, so the list only shrinks, and only on purpose.
(require rackunit racket/list racket/path racket/runtime-path racket/string syntax/modread)

(define-runtime-path root "..")

(define prompt-callees '(pick get-text-from-user get-file get-choices-from-user))

;; (file command) for every command that opens a prompt from its body, 2026-12-18, after ARGS.
(define allowed
  '(("rackmac/annotation-panel.rkt" new-comment)
    ("rackmac/commands.rkt" quick-open)
    ("rackmac/commands.rkt" set-line-endings)
    ("rackmac/commands.rkt" find)
    ("rackmac/commands.rkt" goto-line)
    ("rackmac/commands.rkt" set-language)
    ("rackmac/lang-docling.rkt" docling-go-to-page)
    ("rackmac/library/folders.rkt" remove-library-folder)
    ("rackmac/library/folders.rkt" quick-open)
    ("rackmac/library/sidebar.rkt" new-library-folder)
    ("rackmac/library/sidebar.rkt" rename-library-item)
    ("rackmac/md-format.rkt" insert-link)
    ("rackmac/office.rkt" import-word)
    ("rackmac/saved-searches.rkt" saved-searches)
    ("rackmac/saved-searches.rkt" save-search)
    ("rackmac/templates.rkt" new-from-template)
    ("rackmac/toolbar-file.rkt" add-to-toolbar)))

;; ---- the walker -----------------------------------------------------------------------------------

(define (read-module in source)
  (port-count-lines! in)
  (with-module-reading-parameterization (lambda () (syntax->datum (read-syntax source in)))))

;; Every symbol in head position, at any depth.
(define (heads d)
  (cond [(pair? d) (append (if (symbol? (car d)) (list (car d)) '())
                           (let loop ([x d]) (if (pair? x) (append (heads (car x)) (loop (cdr x))) '())))]
        [else '()]))

;; A define-command's body: what follows the header, without its #:keyword value pairs.
(define (body-of rest)
  (let loop ([r rest])
    (cond [(not (pair? r)) '()]
          [(and (keyword? (car r)) (pair? (cdr r))) (loop (cddr r))]
          [else (cons (car r) (loop (cdr r)))])))

(define (walk d f)
  (f d)
  (let loop ([x d]) (when (pair? x) (walk (car x) f) (loop (cdr x)))))

;; A module's datum -> (listof (list command path-to-the-prompt)), in source order.
(define (prompting-commands d)
  (define body (let ([b (cdddr d)])
                 (if (and (= 1 (length b)) (pair? (car b)) (eq? (caar b) '#%module-begin)) (cdar b) b)))
  (define helpers (make-hasheq))      ; a top-level definition's name -> the heads in it
  (for ([x (in-list body)])
    (when (and (list? x) (>= (length x) 3) (eq? (car x) 'define))
      (define h (cadr x))
      (define name (cond [(symbol? h) h] [(and (pair? h) (symbol? (car h))) (car h)] [else #f]))
      (when name (hash-set! helpers name (heads (cddr x))))))
  (define (path-to name seen)         ; the first way from `name` to a prompt, or #f
    (cond [(memq name prompt-callees) (list name)]
          [(memq name seen) #f]
          [(hash-ref helpers name #f)
           => (lambda (hs) (for/or ([h (in-list hs)])
                             (define p (path-to h (cons name seen)))
                             (and p (cons name p))))]
          [else #f]))
  (define found '())
  (walk d (lambda (x)
            (when (and (list? x) (>= (length x) 2) (eq? (car x) 'define-command)
                       (pair? (cadr x)) (symbol? (car (cadr x))))
              (define p (for/or ([h (in-list (heads (body-of (cddr x))))]) (path-to h '())))
              (when p (set! found (cons (list (car (cadr x)) p) found))))))
  (reverse found))

(define (rkt-files)
  (sort (for/list ([f (in-directory (build-path root "rackmac"))]
                   #:when (regexp-match? #rx"[.]rkt$" (path->string f))
                   #:unless (regexp-match? #rx"(^|/)compiled/" (path->string f)))
          f)
        string<? #:key path->string))

(define (rel f) (path->string (find-relative-path (simple-form-path root) (simple-form-path f))))

(define found
  (for*/list ([f (in-list (rkt-files))]
              [c (in-list (call-with-input-file f (lambda (in) (prompting-commands (read-module in f)))))])
    (list (rel f) (car c) (cadr c))))

;; ---- the tests ------------------------------------------------------------------------------------

(test-case "the walker sees a prompt in a body, through a helper, through a parameter; not a declared one"
  (define src #<<END
#lang racket/base
(define (ask-name) (get-text-from-user "Name" "Name:"))
(define current-prompt (make-parameter (lambda () (pick "Which" '()))))
(define-command (direct) #:title "Direct" (pick "Which" '()))
(define-command (via-helper) (define s (ask-name)) s)
(define-command (via-parameter) ((current-prompt)))
(define-command (declared [n (ask-number "Line")]) #:when (lambda () (pick "not the body" '())) n)
(define-command (plain) (void))
END
    )
  (check-equal? (prompting-commands (read-module (open-input-string src) "scratch.rkt"))
                '((direct (pick))
                  (via-helper (ask-name get-text-from-user))
                  (via-parameter (current-prompt pick)))))

(test-case "R4: commands that open a prompt from their body, on today's list only"
  (define keys (map (lambda (e) (list (car e) (cadr e))) found))
  (printf "R4 (commands that open a prompt from inside their body): ~a; ~a of them call it in the body itself\n"
          (length keys) (for/sum ([e (in-list found)]) (if (= 1 (length (caddr e))) 1 0)))
  (for ([e (in-list found)])
    (printf "  ~a  ~a  via ~a\n" (car e) (cadr e) (string-join (map symbol->string (caddr e)) " -> ")))
  (for ([k (in-list keys)])
    (check-not-false (member k allowed)
                     (format "~a's ~a opens a prompt from its body: declare its arguments instead (docs/COMMAND-ARGS-DESIGN.md)"
                             (car k) (cadr k))))
  (for ([a (in-list allowed)])
    (check-not-false (member a keys)
                     (format "~a's ~a no longer opens a prompt from its body: take it off the allow-list"
                             (car a) (cadr a)))))
