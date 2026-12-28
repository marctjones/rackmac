#lang racket/base
;; A letter typed in a cell of a table in a note, to the end of the frame, for tables of several sizes. No window on the screen. Run:
;;   racket rackmac-shell/bench/table.rkt [CELLS ...]
;; One that is too large to be shown as a table (rackmac-parts/markdown/table.rkt) is said to be so.
(require "headless.rkt" racket/list racket/string
         (only-in "../../rally/rally/main.rkt" focus! window-content)
         (only-in "../../rally/rally/editor.rkt" text-view-select! text-view?)
         (only-in "../../rally/rally/element.rkt" element-children)
         (only-in "../../rally/rally/test.rkt" type!)
         (only-in "../tests/note-looks.rkt" part-elements))
(define sizes (let ([given (vector->list (current-command-line-arguments))]) (if (null? given) '(300 1200) (map string->number given))))
(define columns 6)
(define (line cells) (string-append "| " (string-join cells " | ") " |\n"))
(define (note cells)
  (string-append "Before\n\n" (line (for/list ([c columns]) (format "Column ~a" c))) (line (for/list ([_ columns]) "---"))
                 (string-append* (for/list ([r (in-range (sub1 (quotient cells columns)))]) (line (for/list ([c columns]) (format "cell ~a ~a" r c)))))
                 "\nAfter\n"))
(printf "Racket ~a. Milliseconds, from the key to the end of the frame.\n" (version))
(for ([cells (in-list sizes)])
  (define path (put! (format "table-~a.md" cells) (note cells)))
  (define view (open! path))
  (settle!)
  (define table (let ([all (part-elements (window-content shell) 'table-in-text)]) (and (pair? all) (first all))))
  (cond
    [(not table) (printf "  ~a cells: not shown as a table\n" cells)]
    [else
     (define text (findf text-view? (element-children table)))
     (focus! text)
     (text-view-select! text 3 3)
     (settle!)
     (row (format "a letter, ~a cells" cells)
          (for/list ([_ 30]) (begin0 (timed (lambda () (type! shell "x") (frame!))) (settle!))))])
  (saved! view path)
  (close! view))
(for ([c (in-list (complaints))]) (eprintf "  ~a\n" c))
(exit 0)
