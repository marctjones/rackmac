#lang racket/base
;; From a new process to the first frame, and the picker in it, without a window on the screen. Each run is one start, so run it a few times:
;;   RALLY_HOST=headless HOME=$(mktemp -d) LAUNCHED=<milliseconds since 1970, now> racket rackmac-shell/bench/start.rkt [KEPT-FOLDER]
;; KEPT-FOLDER keeps the parts compiled from one run to the next. Whatever the kernel reported goes to the terminal. It stops with an
;; error when something did not work.
(require racket/list
         (only-in "../../rally/rally/main.rkt" keep-settings! signal-peek window-root)
         (only-in "../../rally/rally/element.rkt" root-focused)
         (only-in "../../rally/rally/test.rkt" current-host-loop headless-window-key! headless-window-type! run-host-step!)
         (only-in "../../rally/rally/private/host/native/driver.rkt" native-window-frame-times)
         "../../rackmac-kernel/main.rkt" "../entries.rkt" "../files.rkt" "../picker.rkt"
         "../settings.rkt" "../start.rkt" "../window.rkt" "../workspace.rkt" (only-in "../../rackmac-kernel/part/text.rkt" document-text rope-length)
         (only-in "../host.rkt") (only-in "../copied.rkt") (only-in "../assistant.rkt"))
(unless (equal? (getenv "RALLY_HOST") "headless") (error 'start "set RALLY_HOST=headless: this opens no window on the screen"))
(void (current-host-loop 'stepped))

(define launched (let ([v (getenv "LAUNCHED")]) (and v (string->number v))))
(define (now) (current-inexact-milliseconds))
(define (tidy ms) (/ (round (* 1000.0 ms)) 1000.0))
(define (row name . ms) (printf "  ~a ~a\n" (string-append name (make-string (max 1 (- 34 (string-length name))) #\space)) (map tidy ms)))
(define (frames) (length (native-window-frame-times window)))
(define (step!) (run-host-step! #:timeout 0.02))
(define (until what ok?)
  (for/or ([_ (in-range 500)]) (or (ok?) (begin (step!) #f)))
  (unless (ok?) (error 'start "~a did not happen; reports: ~s" what (map report-message (recent-reports 9)))))

(define required (now))
(define home (find-system-path 'home-dir))
(keep-settings! application-name)
(define arguments (current-command-line-arguments))
(define questions
  (start-parts! #:file (build-path home "k" "kernel.rktd") #:kept-in (if (positive? (vector-length arguments)) (vector-ref arguments 0) (build-path home "k" "parts"))))
(define loaded (now))
(load-settings!)
(define window (open-shell!))
(define view (new-file!))
(until "the first frame" (lambda () (positive? (frames))))
(define framed (now))
(when launched (row "modules, parts, window, all" (- required launched) (- loaded required) (- framed loaded) (- framed launched)))
(for ([service (in-list '(picker keys menus toolbar))])
  (unless (registry-lookup 'service service) (error 'start "nothing provides ~a: ~s" service (map report-message (recent-reports 9)))))
(for ([_ 10]) (step!))

(define (its-length) (rope-length (document-text (document-record-value (view-record (signal-peek workspace-signal) view)))))
(define field-of (lambda () (root-focused (window-root window))))
(define document-field (field-of))

;; From asking for the picker until the frame that shows it, then a key in it, then Return, which gives the answer.
(define request
  (pick-request "Commands" "Find" #f (for/list ([i (in-range 300)]) (candidate i (format "Command number ~a" i) (and (even? i) "Mod+K") #f)) #f ""))
(define (open-picker!)
  (define answer 'none)
  (define start (now))
  (pick! request (lambda (a) (set! answer a)))
  (until "opening the picker" (lambda () (not (eq? (field-of) document-field))))
  (define opened (now))
  (define before (frames))
  (headless-window-type! window "9")
  (until "a key in the picker" (lambda () (> (frames) before)))
  (define typed (now))
  (headless-window-key! window 'enter)
  (until "the answer" (lambda () (not (eq? answer 'none))))
  (unless (equal? (candidate-title answer) "Command number 9") (error 'start "the picker gave ~s" answer))
  (until "the focus going back" (lambda () (eq? (field-of) document-field)))
  (list (- opened start) (- typed opened) (- (now) typed)))
(define picks (for/list ([_ (in-range 12)]) (open-picker!)))
(define (median xs) (list-ref (sort xs <) (quotient (length xs) 2)))
(apply row "picker, first: open, key, Return" (first picks))
(apply row "picker, median of 11" (for/list ([i 3]) (median (map (lambda (p) (list-ref p i)) (rest picks)))))

;; Escape, and the palette with the commands that there are.
(define escaped 'none)
(pick! request (lambda (a) (set! escaped a)))
(until "opening the picker" (lambda () (not (eq? (field-of) document-field))))
(headless-window-key! window 'escape)
(until "Escape" (lambda () (not escaped)))
(until "the focus going back" (lambda () (eq? (field-of) document-field)))
(void (run! view 'find-command))
(until "Find a Command" (lambda () (not (eq? (field-of) document-field))))
(headless-window-key! window 'escape)
(until "the focus going back" (lambda () (eq? (field-of) document-field)))

;; A key in the document, from the key to the end of the step that shows it.
(define before-typing (its-length))
(define keys
  (sort (for/list ([_ (in-range 400)])
          (define start (now))
          (headless-window-type! window "x")
          (run-host-step! #:timeout 0)
          (- (now) start))
        <))
(until "typing" (lambda () (= (its-length) (+ before-typing 400))))
(row "a key in the document: 50%, 99%" (list-ref keys 200) (list-ref keys 395))
;; A key that is bound: Undo and Redo of all that was typed, by turns, to the end of the step that shows it.
(define bound-keys
  (sort (for/list ([i (in-range 200)])
          (define before (its-length))
          (define start (now))
          (headless-window-key! window #\z #:mods (if (even? i) '(meta) '(meta shift)))
          (run-host-step! #:timeout 0)
          (define took (- (now) start))
          (when (= before (its-length)) (error 'start "key ~a did nothing" i))
          took)
        <))
(row "Undo or Redo by its key: 50%, 99%" (list-ref bound-keys 100) (list-ref bound-keys 197))

(for ([r (in-list (recent-reports 50))]) (eprintf "  ~a ~a: ~a\n" (report-level r) (report-subject r) (report-message r)))
;; such as a part whose answer was refused, for which the window's own took its place
(when (for/or ([r (in-list (recent-reports 50))]) (eq? (report-level r) 'error)) (error 'start "an error was reported"))
(exit 0)
