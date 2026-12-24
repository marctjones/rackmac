#lang racket/base
;; What the side panels cost, without a window on the screen: showing one, and a key in a note while none, the outline, or the outline
;; and the activity log show. The note has 300 headings. Run it a few times:
;;   RALLY_HOST=headless HOME=$(mktemp -d) racket rackmac-shell/bench/panels.rkt [KEPT-FOLDER]
;; KEPT-FOLDER keeps the parts compiled from one run to the next. Whatever the kernel reported goes to the terminal. It stops with an
;; error when something did not work.
(require racket/file racket/list racket/set
         (only-in "../../rally/main.rkt" keep-settings! list-view? list-view-rows signal-peek window-root)
         (only-in "../../rally/element.rkt" element-descendants root-element)
         (only-in "../../rally/item-source.rkt" rows-count)
         (only-in "../../rally/test.rkt" current-host-loop headless-window-type! run-host-step!)
         (only-in "../../rally/host/native/driver.rkt" native-window-frame-times)
         "../../rackmac-kernel/main.rkt" "../files.rkt" "../settings.rkt" "../start.rkt" "../window.rkt" "../workspace.rkt"
         (only-in "../host.rkt") (only-in "../kinds/markdown.rkt"))
(unless (equal? (getenv "RALLY_HOST") "headless") (error 'panels "set RALLY_HOST=headless: this opens no window on the screen"))
(void (current-host-loop 'stepped))

(define (now) (current-inexact-milliseconds))
(define (tidy ms) (/ (round (* 1000.0 ms)) 1000.0))
(define (row name . ms) (printf "  ~a ~a\n" (string-append name (make-string (max 1 (- 40 (string-length name))) #\space)) (map tidy ms)))
(define (step!) (run-host-step! #:timeout 0.02))
(define (until what ok?)
  (for/or ([_ (in-range 500)]) (or (ok?) (begin (step!) #f)))
  (unless (ok?) (error 'panels "~a did not happen; reports: ~s" what (map report-message (recent-reports 9)))))

(define home (find-system-path 'home-dir))
(define arguments (current-command-line-arguments))
(keep-settings! application-name)
(void (start-parts! #:file (build-path home "k" "kernel.rktd") #:kept-in (if (positive? (vector-length arguments)) (vector-ref arguments 0) (build-path home "k" "parts"))))
(load-settings!)
(define window (open-shell!))
(define note (build-path home "note.md"))
(display-lines-to-file (for/list ([i 300]) (format "~a Heading ~a\n\nSome **bold** words and a [link](a.md).\n" (if (zero? (modulo i 5)) "#" "##") i)) note)
(define view (open-file! note))
(until "the first frame" (lambda () (positive? (length (native-window-frame-times window)))))

;; The lists in the window that have this many rows.
(define (lists-with count)
  (filter (lambda (el) (and (list-view? el) (= count (rows-count (list-view-rows el))))) (element-descendants (root-element (window-root window)))))

(define (keys label)
  (collect-garbage)
  (for ([_ 20]) (step!))
  (define times
    (sort (for/list ([_ (in-range 400)])
            (define start (now))
            (headless-window-type! window "x")
            (run-host-step! #:timeout 0)
            (- (now) start))
          <))
  (row (string-append label ": 50%, 99%") (list-ref times 200) (list-ref times 395)))
(define (show! panel ok?)
  (define start (now))
  (define outcome (run! view 'show-panel panel))
  (unless (eq? outcome 'done) (error 'panels "showing ~a: ~s" panel outcome))
  (until (format "showing ~a" panel) ok?)
  (row (format "showing ~a" panel) (- (now) start)))

(until "the look of the note" (lambda () (pair? (hash-keys (document-record-derived (view-record (signal-peek workspace-signal) view))))))
(keys "a key, no panel")
(show! 'outline (lambda () (pair? (lists-with 300))))
(keys "a key, the outline shows")
(show! 'activity (lambda () (pair? (lists-with 0))))
(keys "a key, outline and activity log")

(for ([r (in-list (recent-reports 50))]) (eprintf "  ~a ~a: ~a\n" (report-level r) (report-subject r) (report-message r)))
(exit 0)
