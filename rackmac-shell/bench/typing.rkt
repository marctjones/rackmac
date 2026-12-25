#lang racket/base
;; How long the window stands still for a key, and how long until its edit is in the document: while nothing else runs, and while a command that takes a
;; second holds the kernel's loop (#932). No window. It reads and writes nothing of the person's when HOME is a folder of its own. Run:
;;   RALLY_HOST=headless HOME=$(mktemp -d) racket rackmac-shell/bench/typing.rkt
(require racket/file racket/list (only-in "../../rally/rally/main.rkt" call-now signal-peek)
         "../../rackmac-kernel/main.rkt" "../../rackmac-kernel/part/documents.rkt" "../files.rkt" "../start.rkt" "../typing.rkt" "../workspace.rkt")

(define home (make-temporary-directory))
(define now current-inexact-monotonic-milliseconds)
(define arrived (make-hash))            ; text that was typed -> when it was in the document
(void (register! 'change-listener 'bench (lambda (c) (hash-set! arrived (commit-version c) (now)))))
(define-command (hold-the-loop) #:title "Hold" #:help "Takes a second." (sleep 1))

(define (row label times)
  (define sorted (sort times <))
  (define (at p) (real->decimal-string (list-ref sorted (min (sub1 (length sorted)) (inexact->exact (floor (* p (length sorted)))))) 3))
  (printf "  ~a median ~a  99% ~a  slowest ~a\n" (string-append label (make-string (- 32 (string-length label)) #\space)) (at 0.5) (at 0.99) (at 1)))
(define (version-in view) (snapshot-version (call-service 'documents 'read (document-record-ref (view-record (current-workspace) view)))))

;; n keys in the middle, one each `pause` seconds; every so many of them while the loop is held.
(define (keys view middle n pause #:held-every [held-every #f])
  (define first-version (call-now (lambda () (version-in view))))
  (collect-garbage)
  (define starts
    (for/list ([i (in-range n)])
      (when (and held-every (zero? (modulo i held-every)))
        (let wait () (unless (= (version-in view) (+ first-version i)) (sleep 0.01) (wait)))
        (void (run-command-evt 'hold-the-loop (make-context (current-workspace) #:view view)))
        (sleep 0.05))
      (sleep pause)
      (call-now (lambda () (define start (now)) (send-edits! view 'edit-text (list (list (+ middle i) (+ middle i) "x"))) (cons start (- (now) start))))))
  (let wait () (unless (hash-has-key? arrived (+ first-version n)) (sleep 0.01) (wait)))
  (sleep 0.1)
  (row "the window stands still" (map cdr starts))
  (row "until it is in the document" (for/list ([s (in-list starts)] [v (in-naturals (add1 first-version))]) (- (hash-ref arrived v) (car s)))))

(void (call-now (lambda () (start-parts! #:file (build-path home "kernel" "kernel.rktd") #:kept-in #f))))
(define line (string-append (apply string-append (for/list ([_ (in-range 100)]) "words ")) "\n"))
(define file (build-path home "long.txt"))
(display-to-file (apply string-append (for/list ([_ (in-range 1000)]) line)) file)
(define view (call-now (lambda () (open-file! file))))
(define middle (* 500 (string-length line)))
(call-now (lambda () (for ([i 300]) (send-edits! view 'edit-text (list (list middle middle "x"))))))
(sleep 0.5)
(printf "Racket ~a. Milliseconds. A text of 200 pages.\n" (version))
(for ([_ 3])
  (printf "nothing else runs\n")
  (keys view middle 1000 0.002)
  (printf "a command holds the loop for a second, ten keys meanwhile\n")
  (keys view middle 40 0.05 #:held-every 10))
(delete-directory/files home)
