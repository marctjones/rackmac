#lang racket/base
;; What the whole of Rackmac takes for a key, up to where Rally lays out and draws: from the text view's command to the
;; workspace's signal, in a file of about 200 pages, and in a note of 100 KB whose look is computed in the background meanwhile
;; (#886). No window. It reads and writes nothing of the person's when HOME is a folder of its own. Run:
;;   HOME=$(mktemp -d) racket rackmac-shell/bench/key.rkt [PARTS-FOLDER]
(require racket/file racket/list (only-in "../../rally/main.rkt" call-now signal-peek)
         "../../rackmac-kernel/main.rkt" (only-in "../commands.rkt") "../files.rkt" (only-in "../kinds/markdown.rkt") "../workspace.rkt")

(define shipped (let ([v (current-command-line-arguments)]) (and (positive? (vector-length v)) (vector-ref v 0))))
(define home (make-temporary-directory))
(define (load-shipped!)
  (set-kernel-home! #:file (build-path home "kernel.rktd") #:shipped shipped)
  (define names '("documents" "history" "settings" "text"))
  (define-values (parts _questions) (load-parts! (for/list ([name (in-list names)]) (build-path shipped name))))
  (unless (= (length parts) (length names)) (error 'key "the parts did not load: ~a" (map report-message (recent-reports 4)))))

(define (what-is-computed record) (hash-keys (document-record-derived record)))
(define (now) (current-inexact-milliseconds))
(define (check name outcome) (unless (eq? outcome 'done) (error 'key "~a: ~s" name outcome)))
;; Each piece of work is timed on the interface thread, where the text view is. Between them the thread's other work gets its turn.
(define (row label n work)
  (collect-garbage)
  (define times
    (sort (for/list ([i (in-range n)])
            (when (zero? (modulo i 50)) (sleep 0.06))
            (call-now (lambda () (define collected (current-gc-milliseconds)) (define start (now)) (work i) (list (- (now) start) (- (current-gc-milliseconds) collected) i))))
          < #:key first))
  (define (at p) (real->decimal-string (first (list-ref times (min (sub1 n) (inexact->exact (floor (* p n)))))) 3))
  (define slowest (last times))
  (printf "  ~a median ~a  99% ~a  slowest ~a, number ~a, collecting ~a\n" (string-append label (make-string (- 24 (string-length label)) #\space)) (at 0.5) (at 0.99) (at 1) (third slowest) (second slowest)))

;; A file of so many of these lines, open in a tab.
(define (measure title name line lines)
  (define file (build-path home name))
  (display-to-file (apply string-append (for/list ([_ (in-range lines)]) line)) file)
  (define view (call-now (lambda () (open-file! file))))
  (define middle (* (quotient lines 2) (string-length line)))
  (define (type at)
    (define version (document-record-version (view-record (signal-peek workspace-signal) view)))
    (check 'edit-text (run! view 'edit-text #:source 'key (list (list at at "x")) version)))
  (for ([_ (in-range 300)]) (call-now (lambda () (type middle))))
  (printf "~a\n" title)
  (for ([_ (in-range 3)])
    (row "a key" 1500 (lambda (i) (type (+ middle i))))
    (row "a key at a random place" 1500 (lambda (_) (type (random (* 2 middle)))))
    (row "undo of one step" 200 (lambda (_) (check 'undo (run! view 'undo)))))
  (sleep 0.5)
  (define computed (call-now (lambda () (what-is-computed (view-record (signal-peek workspace-signal) view)))))
  (printf "  computed in the background: ~a\n" computed))

(when shipped (call-now load-shipped!))
(call-now start-kernel!)
(printf "Racket ~a. Milliseconds.\n" (version))
(measure "a text of 200 pages" "long.txt" (string-append (apply string-append (for/list ([_ (in-range 100)]) "words ")) "\n") 1000)
(measure "a note of 100 KB, in Markdown, beside it" "note.md" "The quick **brown** fox jumps over the [lazy](dog.md) dog, and then types another line.\n\n" 1150)
(define reports (recent-reports 50))
(unless (null? reports) (printf "reports: ~s\n" (remove-duplicates (map (lambda (r) (list (report-level r) (report-subject r) (report-message r))) reports))))
(delete-directory/files home)
