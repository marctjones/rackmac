#lang racket/base
;; Follow the Next Command (rackmac #686): what a command calls, in whose code, how long each took, and in which functions the time went. For who writes a part and wonders
;; why it is slow, or whether it is asked at all. The kernel does the following (docs/KERNEL.md §10.1); here is the panel.
(require racket/contract/base racket/list racket/path racket/string
         (only-in "../rally/rally/main.rkt" call-soon signal signal-ref signal-set!) (only-in "../rally/rally/element.rkt" menu-label-text)
         "../rackmac-kernel/main.rkt" "entries.rkt" "menus.rkt" "panel.rkt" "part-name.rkt" "what-does-this.rkt" "window.rkt" "workspace.rkt")
(provide follow-next-command open-followed-function
         (contract-out [followed-command (-> (or/c #f trace?))]))     ; the last that was followed

(define last-trace (signal #f))
(define (followed-command) (signal-ref last-trace))
(define (tell! words) (call-soon (lambda () (change-workspace! (message-change (make-message words #:level 'info))))))

;; Those that only lead to the one that is meant.
(define on-the-way '(follow-next-command find-command show-panel))

(define-command (follow-next-command)
  #:title "Follow the Ne&xt Command" #:help "Lists what the next command calls, whose code that is, and where its time goes." #:repeatable? #f
  (follow-next! (lambda (name) (not (memq name on-the-way)))
                (lambda (t)
                  (call-soon (lambda ()
                               (signal-set! last-trace t)
                               (tell! (format "\u201C~a\u201D took ~a." (title-of (trace-command t)) (in-ms (trace-ms t))))
                               (define w (current-workspace))
                               (unless (panel-in-front? (shown-layout w) 'followed-command) (void (run-from-window! (active-view w) 'show-panel 'followed-command)))))))
  (tell! "The next command is followed."))

;; ---- in words -------------------------------------------------------------------------------------------

(define (title-of name)
  (define e (registry-lookup 'command name))
  (if e (string-trim (menu-label-text (command-title (entry-value e))) "\u2026" #:left? #f) (symbol->string name)))
(define (in-ms ms)
  (define tenths (inexact->exact (round (* 10 ms))))
  (format "~a.~a ms" (quotient tenths 10) (remainder tenths 10)))

(define (call-words c)
  (define subject (traced-call-subject c))
  (define said (and subject (format "~a" (if (path? subject) (file-name-from-path subject) subject))))
  ;; a procedure without a name is called after its place: file, line and column
  (define at (and said (regexp-match #rx"([^/\\\\]+):([0-9]+):[0-9]+$" said)))
  (define what (cond [at (format "~a, ~a line ~a" (traced-call-role c) (second at) (third at))] [else (or said (symbol->string (traced-call-role c)))]))
  (string-append what (if (traced-call-failed? c) " (failed)" "")))

;; ---- the rows -------------------------------------------------------------------------------------------

;; The calls as a tree: ((call child ...) ...), from their depths.
(define (calls->tree calls)
  (let next ([calls calls])
    (cond
      [(null? calls) '()]
      [else
       (define-values (inside others) (splitf-at (cdr calls) (lambda (c) (> (traced-call-depth c) (traced-call-depth (car calls))))))
       (cons (cons (car calls) (next inside)) (next others))])))

;; Calls of the same that follow each other and call nothing are one row, with how many there were.
(define (alike? a b)
  (and (null? (cdr a)) (null? (cdr b)) (equal? (call-words (car a)) (call-words (car b))) (eq? (traced-call-owner (car a)) (traced-call-owner (car b)))))
(define (tree->rows tree key)
  (let next ([tree tree] [i 0])
    (cond
      [(null? tree) '()]
      [else
       (define-values (same others) (splitf-at tree (lambda (t) (or (eq? t (car tree)) (alike? t (car tree))))))
       (define c (caar tree))
       (define (all of) (in-ms (for/sum ([t (in-list same)]) (of (car t)))))
       (define mine (cons i key))
       (cons (panel-item mine
                         (list (if (null? (cdr same)) (call-words c) (format "~a, ~a times" (call-words c) (length same)))
                               (part-name (traced-call-owner c)) (all traced-call-ms) (all traced-call-own-ms))
                         #f (tree->rows (cdar tree) mine) (null? key))
             (next others (add1 i)))])))

(struct followed-function (place title)
  #:transparent #:methods gen:presentable [(define (present-text f) (followed-function-title f)) (define (present-title f) (followed-function-title f))])
(define-presentation-type followed-function
  #:contract followed-function? #:noun "function" #:default 'open-followed-function #:examples (list (followed-function (cons (build-path "main.rkt") 3) "wrap, main.rkt line 3"))
  #:doc "A function in which a followed command spent its time.")
(define-command (open-followed-function [f followed-function-type #:from-subject])
  #:title "Go to This Function" #:help "Opens the program where this function is." #:repeatable? #f
  (call-soon (lambda () (open-source! (followed-function-place f)))))

;; Where the function is, as a path and a line, or #f for one of Racket's own or without a file here. owners: whose code ran. A module of a part's is named by its place in the folder.
(define (place-of at owners)
  (define source (and at (srcloc-source at)))
  (define name (if (symbol? source) (symbol->string source) source))
  (define file
    (cond [(not (path-string? name)) #f]
          [(absolute-path? name) (and (file-exists? name) name)]
          [else (for*/first ([o (in-list owners)] [folder (in-value (owner-source o))] #:when (path? folder) [p (in-value (build-path folder name))] #:when (file-exists? p)) p)]))
  (and file (not (in-racket? file)) (cons (simple-form-path file) (or (srcloc-line at) 1))))
(define (in-racket? file) (regexp-match? #rx"[/\\\\]collects[/\\\\]" (if (path? file) (path->string file) file)))

(define most-functions 30)
(define (function-rows t)
  (define called (remove-duplicates (cons 'person (map traced-call-owner (trace-calls t)))))
  (define owners (filter (lambda (o) (memq (owner-id o) called)) (loaded-owners)))
  (define found
    (for*/list ([p (in-list (trace-places t))] [place (in-value (place-of (traced-place-site p) owners))] #:when place) (cons place p)))
  (for/list ([f (in-list (take (sort found > #:key (lambda (f) (traced-place-all-ms (cdr f)))) (min most-functions (length found))))] [i (in-naturals)])
    (define p (cdr f))
    (define where (format "~a line ~a" (file-name-from-path (caar f)) (cdar f)))
    (define title (if (traced-place-name p) (format "~a, ~a" (traced-place-name p) where) where))
    (panel-item (list 'function i) (list title "" (in-ms (traced-place-all-ms p)) (in-ms (traced-place-ms p))) (followed-function (car f) title) '() #f)))

(define (rows _ctx)
  (define t (signal-ref last-trace))
  (cond
    [t
     (define left-out (trace-left-out t))
     (define functions (function-rows t))
     (append
      (list (panel-item 'command (list (title-of (trace-command t)) "" (in-ms (trace-ms t)) "") #f
                        (append (tree->rows (calls->tree (trace-calls t)) '())
                                (if (zero? left-out) '() (list (panel-item 'left-out (list (format "and ~a more calls" left-out) "" "" "") #f '() #f))))
                        #t))
      (if (null? functions) '() (list (panel-item 'functions '("Where the time went, about" "" "" "") #f functions #t))))]
    [else '()]))

(void (register! 'panel 'followed-command
                 (panel "Followed Command" 'bottom rows #:type (lambda (v) (and (followed-function? v) 'followed-function)) #:activate-on 'double
                        #:columns '(("Call" #f) ("Part" 150) ("Time" 90) ("In itself" 90)) #:empty "Choose Tools > Follow the Next Command, and then a command."))
      (register! 'menu-item 'follow-next-command (menu-item 'follow-next-command 'tools 20 40)))
