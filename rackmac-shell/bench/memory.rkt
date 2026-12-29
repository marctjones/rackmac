#lang racket/base
;; What a long day leaves behind: again and again a note, a Word document, a sheet and a deck are opened, changed, changed back, looked through with Find,
;; saved and closed. After each round the memory in use after a collection, and what the system says that the process has. No window on the screen. Run:
;;   racket rackmac-shell/bench/memory.rkt [ROUNDS]
;; What is the same after each round is given back; what grows by as much each time is not.
(require "headless.rkt" "made.rkt" ffi/unsafe racket/match racket/port racket/string racket/system
         (only-in "../../rally/rally/main.rkt" focus!)
         (only-in "../../rally/rally/grid.rkt" grid-view-select! grid-view?)
         (only-in "../../rally/rally/element.rkt" element-type element-type-name)
         (only-in "../../rally/rally/editor.rkt" text-view-select! text-view?)
         (only-in "../../rally/rally/test.rkt" click! find press! type!)
         (only-in "../workspace.rkt" run! run-in-focus!))
(define rounds (match (current-command-line-arguments) [(vector n) (string->number n)] [_ 12]))
;; Megabytes: Racket's own, and all that the process has, with what the drawing library and the system took for it.
(define pid ((get-ffi-obj "getpid" #f (_fun -> _int))))
(define (racket-now) (for ([_ 3]) (collect-garbage)) (quotient (current-memory-use) 1000000))
(define (process-now)
  (quotient (string->number (string-trim (with-output-to-string (lambda () (system* "/bin/ps" "-o" "rss=" "-p" (number->string pid)))))) 1000))

(define files
  (list (list "day.md" (string->bytes/utf-8 (long-note 1000)) text-view?)
        (list "day.docx" (long-document) text-view?)
        (list "day.xlsx" (large-sheet 10000) grid-view?)
        (list "day.pptx" (large-deck 30) (lambda (e) (eq? (element-type-name (element-type e)) 'slide-canvas)))))
;; One letter or number, as a person puts it in each.
(define (type-in! kind it)
  (match kind
    ["day.xlsx" (focus! it) (grid-view-select! it '(cell 5 1)) (settle!) (type! shell "7") (press! shell 'enter)]
    ["day.pptx" (press! shell 'home) (settle!) (click! (find shell #:role 'image #:name #rx"^Slide 1 of"))
                (soon "the box" (lambda () (not (eq? (focused) it)))) (type! shell "x") (settle!) (press! shell 'escape)]
    [_ (focus! it) (text-view-select! it 0 0) (settle!) (type! shell "x")])
  (settle!))
(define (use! name content is?)
  (define path (put! name content))
  (define view (open! path))
  (define (it) (the-shown is?))
  (soon name it)
  (settle!)
  (define (change!)
    (define before (value-of view))
    (type-in! name (it))
    (soon (string-append name " to change") (lambda () (not (eq? before (value-of view))))))
  (change!)
  (void (run! view 'undo))
  (settle!)
  (void (run-in-focus! view 'find-in-text))
  (settle!)
  (type! shell "Item")
  (settle!)
  (press! shell 'escape)
  (settle!)
  (change!)
  (saved! view path)
  (settle!)
  (close! view))

(printf "Racket ~a. Megabytes after a collection.\n" (version))
(settle!)
(printf "  at the start  Racket ~a  the process ~a\n" (racket-now) (process-now))
(for ([i (in-range 1 (add1 rounds))])
  (for ([f (in-list files)]) (apply use! f))
  (printf "  after round ~a  Racket ~a  the process ~a\n" i (racket-now) (process-now))
  (flush-output))
(for ([c (complaints)]) (eprintf "  ~a\n" c))
(exit 0)
