#lang racket/base
;; The pages of a long document for Print and Export as PDF, without a window on the screen: how long they take, and the longest time meanwhile in which the window did nothing
;; else. Run:
;;   RALLY_HOST=headless HOME=$(mktemp -d) racket rackmac-shell/bench/printing.rkt FILE ...
;;   racket rackmac-shell/bench/printing.rkt --make FOLDER     makes long.docx and long.md there, to give each version the same
(require racket/file racket/list racket/path racket/string
         (only-in "../../rally/rally/main.rkt" call-soon keep-settings! signal-peek)
         (only-in "../../rally/rally/test.rkt" current-host-loop run-host-step!)
         "../../rackmac-kernel/main.rkt" "../files.rkt" "../printing.rkt" "../settings.rkt" "../start.rkt" "../window.rkt" "../workspace.rkt" (only-in "../host.rkt")
         (only-in "made.rkt" long-document))
(define arguments (vector->list (current-command-line-arguments)))

(when (and (pair? arguments) (equal? (first arguments) "--make"))
  (define folder (second arguments))
  (make-directory* folder)
  (call-with-output-file (build-path folder "long.docx") #:exists 'truncate (lambda (out) (write-bytes (long-document) out)))
  (call-with-output-file (build-path folder "long.md") #:exists 'truncate
    (lambda (out)
      (for ([n 1500])
        (when (zero? (remainder n 10)) (fprintf out "## Part ~a\n\n" n))
        (fprintf out "Paragraph ~a has **strong** and _slanted_ words, ~a\n\n" n (string-join (for/list ([i 30]) (format "word~a" (remainder (* (add1 n) (+ i 7)) 997))) " ")))))
  (exit 0))

(unless (equal? (getenv "RALLY_HOST") "headless") (error 'printing "set RALLY_HOST=headless: this opens no window on the screen"))
(void (current-host-loop 'stepped))
(define (now) (current-inexact-milliseconds))
(define (step!) (run-host-step! #:timeout 0.001))
(define (settle!) (for ([_ 300]) (run-host-step! #:timeout 0.01)))
(define home (find-system-path 'home-dir))
(keep-settings! application-name)
(void (start-parts! #:file (build-path home "k" "kernel.rktd") #:kept-in (build-path home "k" "parts")))
(load-settings!)
(void (open-shell!))
(settle!)

(printf "Racket ~a. Milliseconds.\n" (version))
(for ([file (in-list arguments)])
  (define view (open-file! (simple-form-path file)))
  (settle!)
  (for ([_ 5])
    (collect-garbage)
    (define w (signal-peek workspace-signal))
    (define-values (made longest before began) (values #f 0 (now) (now)))
    ;; how late each turn of the window comes
    (define (turn) (define at (now)) (set! longest (max longest (- at before))) (set! before at) (unless made (void (call-soon turn))))
    (void (call-soon turn))
    (void (pages-of (view-record w view) w view (lambda (its) (set! made its)) raise))
    (let loop () (unless made (step!) (loop)))
    (define took (- (now) began))
    (step!)
    (printf "  ~a  ~a pages in ~a, the window waited at most ~a\n" (file-name-from-path file) (length made) (round took) (round longest))))
