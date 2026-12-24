#lang racket/base
;; What the whole of Rackmac takes for a key, up to where Rally lays out and draws: from the text view's command to the
;; workspace's signal, in a file of about 200 pages, open in a tab. No window. It reads and writes nothing of the person's when
;; HOME is a folder of its own. Run:
;;   HOME=$(mktemp -d) racket rackmac-shell/bench/key.rkt [PARTS-FOLDER]
(require racket/file racket/list (only-in "../../rally/main.rkt" call-now signal-peek)
         "../../rackmac-kernel/main.rkt" (only-in "../commands.rkt") "../files.rkt" "../workspace.rkt")

(define shipped (let ([v (current-command-line-arguments)]) (and (positive? (vector-length v)) (vector-ref v 0))))
(define home (make-temporary-directory))
(define paragraph (string-append (apply string-append (for/list ([_ (in-range 100)]) "words ")) "\n"))
(define file (build-path home "note.txt"))
(display-to-file (apply string-append (for/list ([_ (in-range 1000)]) paragraph)) file)
(define view #f)
(define (document-version) (document-record-version (view-record (signal-peek workspace-signal) view)))
(define (type at) (check 'edit-text (run! view 'edit-text #:source 'key (list (list at at "x")) (document-version))))
(define (check name outcome) (unless (eq? outcome 'done) (error 'key "~a: ~s" name outcome)))

(define (row label n work)
  (collect-garbage)
  (define times (sort (for/list ([i (in-range n)]) (define start (current-inexact-milliseconds)) (work i) (- (current-inexact-milliseconds) start)) <))
  (define (at p) (real->decimal-string (list-ref times (min (sub1 n) (inexact->exact (floor (* p n))))) 3))
  (printf "  ~a median ~a  99% ~a  slowest ~a\n" (string-append label (make-string (- 24 (string-length label)) #\space)) (at 0.5) (at 0.99) (at 1)))

(define (measure)
  (when shipped
    (set-kernel-home! #:file (build-path home "kernel.rktd") #:shipped shipped)
    (define-values (_parts _questions)
      (load-parts! (for/list ([name (in-list '("documents" "history" "settings" "text"))]) (build-path shipped name))))
    (void))
  (start-kernel!)
  (set! view (open-file! file))
  (for ([i (in-range 300)]) (type 300000))
  (printf "Racket ~a, 200 pages of text in a tab. Milliseconds.\n" (version))
  (for ([round (in-range 3)])
    (printf "--- round ~a\n" (add1 round))
    (row "a key" 3000 (lambda (i) (type (+ 300000 i))))
    (row "a key at a random place" 3000 (lambda (_) (type (random 600000))))
    (row "undo of one step" 200 (lambda (_) (check 'undo (run! view 'undo))))))
(call-now measure)   ; on the interface thread, where the text view is
(define reports (recent-reports 50))
(unless (null? reports) (printf "reports: ~s\n" (remove-duplicates (map (lambda (r) (list (report-level r) (report-subject r) (report-message r))) reports))))
(delete-directory/files home)
