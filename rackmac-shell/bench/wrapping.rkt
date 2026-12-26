#lang racket/base
;; What it costs that a part's procedures are handed over (rackmac-elements/handed.rkt): one call of Rally's by a part, and one more in
;; which Rally calls the part back, beside the same calls from the window's own code. Opens no window. Run:
;;   RALLY_HOST=headless HOME=$(mktemp -d) racket rackmac-shell/bench/wrapping.rkt
(require racket/file racket/list (only-in "../../rally/rally/main.rkt" call-now signal signal-peek signal-update!)
         "../../rackmac-elements/main.rkt" "../../rackmac-kernel/main.rkt" (only-in "../../rackmac-kernel/window.rkt" call-view) (only-in "../panel.rkt" panel-content panel-named)
         (only-in "../views.rkt"))

(define calls 5000)
(define rounds 15)
(define (run-of n f) (for ([_ (in-range n)]) (f)))
(define (microseconds f)
  (define start (current-inexact-monotonic-milliseconds))
  (run-of calls f)
  (* 1000 (/ (- (current-inexact-monotonic-milliseconds) start) calls)))

(define folder (make-temporary-directory))
(define home (build-path folder "timed"))
(make-directory home)
(display-to-file "(part 1 (id timed) (needs (view elements)))" (build-path home "part.rktd"))
(display-to-file
 (format "#lang rackmac/part
(require rackmac/elements rackmac/shell)
(provide start)
(define (start _)
  (define s (signal 0))
  (define (us f)
    (define start (current-inexact-monotonic-milliseconds))
    (for ([_ (in-range ~a)]) (f))
    (* 1000 (/ (- (current-inexact-monotonic-milliseconds) start) ~a)))
  (define took '())
  (register! 'panel 'timed
    (panel \"Timed\" 'right (element-view \"Timed\" (lambda ()
      (set! took (cons (list (us (lambda () (signal-peek s))) (us (lambda () (signal-update! s add1)))) took))
      (text \"done\")))))
  (lambda () took))
" calls calls)
 (build-path home "main.rkt"))

(set-kernel-home! #:file (build-path folder "k" "kernel.rktd") #:shipped (build-path folder "none"))
(define-values (_manifest hash) (read-part-manifest home))
(define part (load-part! home #:from 'person #:approval (make-approval hash 'timed '((view elements)))))
(define build (element-view-build (panel-content (panel-named 'timed))))
(define s (signal 0))
(define own
  (call-now (lambda ()
              (for/list ([_ (in-range rounds)])
                (call-view build)
                (list (microseconds (lambda () (signal-peek s))) (microseconds (lambda () (signal-update! s add1))))))))
(define parts (call-part part (part-started part)))
(unless (= (length parts) rounds) (error 'wrapping "the part ran ~a times" (length parts)))
(define (median xs) (real->decimal-string (list-ref (sort xs <) (quotient (length xs) 2)) 3))
(printf "Microseconds a call, median of ~a rounds of ~a.\n" rounds calls)
(for ([name '("a call of Rally's       " "and Rally calls it back ")] [at (list first second)])
  (printf "  ~a the window's own code ~a  a part ~a\n" name (median (map at own)) (median (map at parts))))
(for ([r (in-list (recent-reports 5))]) (eprintf "  ~a: ~a\n" (report-level r) (report-message r)))
(delete-directory/files folder)
