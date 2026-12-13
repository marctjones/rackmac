#lang racket/base
;; Measures the Phase 2 spike against docs/TEXT-ENGINE-DESIGN.md §6's criteria 1, 2 and 6 on a
;; SHOWN window (a canvas that is never shown paints nothing to the screen):
;;
;;   racket tools/text-view-spike/bench.rkt DIR [quick] [direct] [no-blit] [front]
;;
;; DIR holds the files rackmac-text/bench/bench.rkt writes (`racket rackmac-text/bench/bench.rkt
;; gen DIR`; this script runs it when they are missing). Never commit them. `quick` runs fewer
;; frames and keystrokes.
;;
;; It opens one window at a time (1100 x 800, without taking keyboard focus: no-front; `front` lets
;; it come to the front, for a run by the person at the Mac) and drives the view by calling its
;; own methods: no keystroke or click is sent through the system.
;;
;;   open      from the file's path to the end of the first paint on screen: read the bytes,
;;             build the editor-state, make and show the window, lay out and draw the first rows
;;   scroll    frames paced at 60 Hz; each frame moves the view (by 2 rows, 10 or a page) and
;;             repaints it with refresh-now (draw and flush to the window). A frame is dropped
;;             when its work takes more than 16.7 ms. GC time during the run is reported.
;;   typing    one character inserted at the end of the document, each through the view's key
;;             handler: the transaction (with undo history), the layout and the repaint with
;;             flush. Not included: the system delivering the key to Racket, and the compositor
;;             putting the flushed frame on the display (at most one refresh, 8 to 16 ms).
;;   2 views   the same with two views of one state in one window, both repainted per keystroke.
(require "no-front-unless.rkt")      ; first: the window must not take keyboard focus (unless `front`)
(require racket/class racket/gui/base racket/list racket/string racket/math racket/format racket/file racket/system
         racket/runtime-path
         "view.rkt" "layout.rkt" "../../rackmac-text/main.rkt")

(define-runtime-path model-bench "../../rackmac-text/bench/bench.rkt")
(define args (current-command-line-arguments))
(define dir (vector-ref args 0))
(define (flag? f) (for/or ([a (in-vector args 1)]) (equal? a f)))
(define quick? (flag? "quick"))
(define buffered? (not (flag? "direct")))      ; direct: paint straight onto the canvas's dc
(define blit? (not (flag? "no-blit")))   ; no-blit: draw the whole view every frame, scrolled or not
(define big (build-path dir "short-100mb.txt"))
(define line (build-path dir "oneline-5mb.txt"))
(unless (and (file-exists? big) (file-exists? line))
  (printf "writing the test files into ~a\n" dir)
  (system* (find-executable-path "racket") model-bench "gen" dir))

(define frames (if quick? 60 240))
(define keystrokes (if quick? 60 300))
(define budget 16.7)

(define (now) (current-inexact-milliseconds))
(define (pct xs p)
  (define v (list->vector (sort xs <)))
  (vector-ref v (min (sub1 (vector-length v)) (exact-floor (* p (vector-length v))))))
(define (summary xs)
  (format "p50 ~a  p95 ~a  max ~a ms; over ~a ms: ~a of ~a"
          (~r (pct xs 0.5) #:precision 2) (~r (pct xs 0.95) #:precision 2) (~r (apply max xs) #:precision 2)
          budget (count (lambda (x) (> x budget)) xs) (length xs)))

;; A shown window with n views of one doc. Returns the frame and the views after the first paint
;; of every view, and how long that took from `t0`.
(define (show-window d n #:prose? prose? #:t0 t0)
  (define f (new frame% [label "Rackmac text view spike"] [width 1100] [height 800] [x 40] [y 40]))
  (define p (new horizontal-panel% [parent f]))
  (define vs (for/list ([i n]) (new text-view% [parent p] [doc d] [prose? prose?] [wrap? prose?] [buffered? buffered?] [blit? blit?])))
  (send f show #t)
  (let loop ()
    (unless (andmap (lambda (v) (pair? (send v paint-times))) vs)
      (yield)
      (sleep 0.001)
      (loop)))
  (values f vs (- (now) t0)))

;; Paced frames: each starts on a 60 Hz tick; work is (step!) then a synchronous repaint.
(define (run-frames vs n step!)
  (define gc0 (current-gc-milliseconds))
  (define start (now))
  (define work
    (for/list ([i n])
      (define tick (+ start (* i (/ 1000.0 60))))
      (let wait () (when (< (now) tick) (yield) (wait)))
      (define t (now))
      (define g (current-gc-milliseconds))
      (step!)
      (for ([v vs]) (send v refresh-now))
      (list (- (now) t) (- (current-gc-milliseconds) g) (send (car vs) last-frame-kind))))
  (set! last-gc-overruns (count (lambda (w) (and (> (car w) budget) (> (cadr w) 0))) work))
  ;; how each frame over budget was made: 'whole, 'moved, or the number of rows drawn
  (set! last-over-kinds (for/list ([w work] #:when (> (car w) budget)) (caddr w)))
  (values (map car work) (- (current-gc-milliseconds) gc0)))
(define last-gc-overruns 0)
(define last-over-kinds '())

(define (report label xs gc)
  (printf "  ~a: ~a (~a of them with a collection); GC ~a ms\n" label (summary xs) last-gc-overruns gc)
  ;; how they were made: moved (a scroll), whole, or the number of rows drawn
  (unless (null? last-over-kinds)
    (printf "    frames over budget: ~a\n"
            (string-join (for/list ([k (remove-duplicates last-over-kinds)])
                           (format "~a ~a" (count (lambda (x) (equal? x k)) last-over-kinds)
                                   (if (number? k) (format "drew ~a row~a" k (if (= k 1) "" "s")) k)))
                         ", "))))

(define (measure-file path label #:prose? prose?)
  (collect-garbage) (collect-garbage)
  (printf "\n~a, ~a\n" label (if prose? "wrapped at the prose measure" "not wrapped"))
  (define t0 (now))
  (define s (open-state path))
  (define t-state (- (now) t0))
  (define d (make-shared-doc s))
  (define-values (f vs open-ms) (show-window d 1 #:prose? prose? #:t0 t0))
  (define v (car vs))
  (printf "  open: ~a ms (read and build the state ~a ms; window and first paint ~a ms); first paint itself ~a ms\n"
          (~r open-ms #:precision 0) (~r t-state #:precision 0) (~r (- open-ms t-state) #:precision 0)
          (~r (car (send v paint-times)) #:precision 1))
  (define lh (lay-line-h (send v current-layout)))
  (define-values (cw ch) (send v get-client-size))
  ;; scrolling down, two rows a frame, then a page a frame
  (define-values (slow gc1) (run-frames vs frames (lambda () (send v scroll-by! (* 2 lh)))))
  (report "scroll down, 2 rows a frame" slow gc1)
  (define-values (mid gc5) (run-frames vs frames (lambda () (send v scroll-by! (* 10 lh)))))
  (report "scroll down, 10 rows a frame" mid gc5)
  (define-values (fast gc2) (run-frames vs frames (lambda () (send v scroll-by! ch))))
  (report "scroll down, a page a frame" fast gc2)
  (printf "  (now at offset ~a of ~a)\n" (send v get-top) (editor-state-length (shared-doc-state d)))
  (define-values (up gc3) (run-frames vs frames (lambda () (send v scroll-by! (- ch)))))
  (report "scroll up, a page a frame" up gc3)
  (define-values (up2 gc6) (run-frames vs frames (lambda () (send v scroll-by! (* -2 lh)))))
  (report "scroll up, 2 rows a frame" up2 gc6)
  ;; typing at the end
  (define len (editor-state-length (shared-doc-state d)))
  (send v set-caret! len)
  (define tj (now))
  (send v show-caret!)
  (send v refresh-now)
  (printf "  jump to the end and paint: ~a ms\n" (~r (- (now) tj) #:precision 1))
  (define-values (typing gc4)
    (run-frames vs keystrokes
                (lambda () (send v handle-key! (string-ref "the quick brown fox " (random 20))))))
  (report "typing at the end (key, transaction, layout, paint)" typing gc4)
  (send f show #f)
  (values open-ms typing))

(define (two-views path label)
  (collect-garbage) (collect-garbage)
  (printf "\n~a, two views of one state\n" label)
  (define d (make-shared-doc (open-state path)))
  (define-values (f vs open-ms) (show-window d 2 #:prose? #t #:t0 (now)))
  (define a (car vs)) (define b (cadr vs))
  (define len (editor-state-length (shared-doc-state d)))
  (send a set-caret! len)
  (send a show-caret!)
  (define-values (typing gc) (run-frames vs keystrokes (lambda () (send a handle-key! #\x))))
  (report "typing in one, both repainted" typing gc)
  ;; b, scrolled to the end too, shows a's typing
  (send b set-caret! (editor-state-length (shared-doc-state d)))
  (send b show-caret!)
  (define shown (for/or ([r (send b visible-rows)])
                  (regexp-match? #rx"xxxxx" (text-ref-string (lay-text (send b current-layout)) (row-start r)
                                                              (or (row-next r) (text-length (lay-text (send b current-layout))))))))
  (printf "  the other view shows the typed text: ~a\n" shown)
  (send f show #f))

(define (with-output-to-string* thunk) (let ([o (open-output-string)]) (parameterize ([current-output-port o]) (thunk)) (get-output-string o)))
(define (string-trim* s) (regexp-replace* #rx"[\r\n]+$" s ""))
(define (load-average) (string-trim* (with-output-to-string* (lambda () (system "sysctl -n vm.loadavg")))))
(printf "Rackmac text view spike: racket/draw through rackmac/ui/gfx.rkt\n")
(printf "load average at the start ~a\n" (load-average))
(printf "Racket ~a ~a; ~a; display backing scale ~a\n" (version) (system-type 'vm)
        (string-trim* (with-output-to-string* (lambda () (system "sysctl -n machdep.cpu.brand_string"))))
        (get-display-backing-scale))

(printf "painting ~a; ~a\n" (if buffered? "into an image, then onto the canvas" "straight onto the canvas")
        (if blit? "a scroll moves the last frame and draws what came into view; an edit draws the rows it changed" "every frame drawn whole"))
(call-with-values (lambda () (measure-file big "100 MB, short lines" #:prose? #t)) void)
(call-with-values (lambda () (measure-file big "100 MB, short lines" #:prose? #f)) void)
(call-with-values (lambda () (measure-file line "5 MB, one line" #:prose? #t)) void)
(call-with-values (lambda () (measure-file line "5 MB, one line" #:prose? #f)) void)
(two-views big "100 MB, short lines")
(printf "\nload average at the end ~a\n" (load-average))
(exit 0)
