#lang racket/base
;; Wave F, piece F0 (docs/TEXT-ENGINE-DESIGN.md §8, "Phase 4, F0"): Markdown in the engine's decorated
;; view against Phase 2's speed criteria (§6: open, scroll with no dropped frames, typing under 16 ms),
;; on one page of notes and on large notes, the way bench.rkt measures plain text:
;;
;;   racket tools/text-view-spike/f0-bench.rkt [quick] [front]
;;
;; The notes: a page written here (headings of three levels, tasks, prose, a picture), and the 300 KB
;; benchmark note (rackmac-markdown/tests/fixtures/notes-300k.md) alone and ten times over (3 MB).
;; Each is an engine state of kind 'markdown (text-engine/document.rkt's make-engine-state) with the
;; structure field on Markdown, as a tab of markdown-mode has it, shown in a decorated
;; text-view% in a 1100 by 800 window that never takes keyboard focus (no-front, unless `front`).
;;
;;   in-process   one keystroke without a window, in stages: the transaction (every field: undo, the
;;                structure, the Formatted styles, checkboxes and pictures), the layout rebuilt from
;;                the decorations, the frame drawn into an image at 2x. At the end, in a heading and
;;                in the middle of a paragraph; and the same transaction on a plain-text state.
;;   open         from the text to the first paint on screen (state, window, layout, first frame)
;;   scroll       frames paced at 60 Hz, 2 rows or a page a frame, down then up; over 16.7 ms is late
;;   typing       keystrokes through the view's key handler, repainted and flushed, at the end and
;;                in a heading in the middle
;;   (last)       the 3 MB note again with the structure field on paragraphs, without Markdown's provider
;;   click        a checkbox ticked through click-replace!, repainted and flushed (on the page only:
;;                the 300 KB note has no tasks)
(require "no-front-unless.rkt")
(require racket/class racket/gui/base racket/list racket/string racket/math racket/format racket/file
         racket/system racket/runtime-path
         "../../rackmac/text-engine/document.rkt" "../../rackmac/text-engine/view.rkt"
         "../../rackmac/text-engine/layout.rkt" "../../rackmac/text-engine/structure.rkt" (only-in "../../rackmac/ext/markdown/md-structure.rkt" markdown-structure-provider)
         "../../rackmac-text/main.rkt")

(define-runtime-path fixture "../../rackmac-markdown/tests/fixtures/notes-300k.md")
(define args (vector->list (current-command-line-arguments)))
(define quick? (member "quick" args))
(define frames (if quick? 60 240))
(define keystrokes (if quick? 60 300))
(define budget 16.7)
(define (now) (current-inexact-milliseconds))
(define (pct xs p) (let ([v (list->vector (sort xs <))]) (vector-ref v (min (sub1 (vector-length v)) (exact-floor (* p (vector-length v)))))))
(define (summary xs)
  (format "p50 ~a  p95 ~a  max ~a ms; over ~a: ~a of ~a" (~r (pct xs 0.5) #:precision 2) (~r (pct xs 0.95) #:precision 2)
          (~r (apply max xs) #:precision 2) budget (count (lambda (x) (> x budget)) xs) (length xs)))
(define (mean xs) (/ (apply + xs) (length xs)))

;; ---- the notes ----

(define dir (make-temporary-file "f0-bench-~a" 'directory))
(let ([bm (make-bitmap 640 300)])
  (define dc (new bitmap-dc% [bitmap bm]))
  (send dc set-brush (make-color 74 124 74) 'solid) (send dc draw-rectangle 0 0 640 300)
  (send bm save-file (build-path dir "chart.png") 'png))
(define page
  (string-append
   "# Harper v. Lindqvist\n\nNotes from the client meeting on 12 December. The engagement letter is signed and the retainer "
   "has been received; the first invoice goes out at the end of the month.\n\n## Next steps\n\n"
   "- [x] Send the engagement letter\n- [ ] Request the 2024 lease from the landlord's counsel\n"
   "- [ ] Draft the timeline of the dispute for the client to check\n- [ ] Book the conference room\n\n"
   "### Billing so far\n\n![Hours by week](chart.png)\n\nThe hours above cover the first six weeks. Most of the time "
   "went to reading the lease and the correspondence; drafting starts next week.\n\n## Open questions\n\n"
   "Whether the notice of 3 March was served on the right address, and whether the landlord accepted rent after it.\n"))
(define note300 (file->string fixture))
(define note3m (string-append* (for/list ([i 10]) note300)))

(define markdown-structure? (make-parameter #t))
(define (md-state str)
  (define s (make-engine-state str #:kind 'markdown))
  (if (not (markdown-structure?)) s
  (apply-transaction s (make-transaction s #:effects (list (effect structure-provider-effect markdown-structure-provider))))))

;; ---- in-process: a keystroke in stages ----

(define hidden (new frame% [label "f0"]))
(define (in-process label str)
  (define t0 (now))
  (define s0 (md-state str))
  (define t-state (- (now) t0))
  (define d (make-shared-doc s0))
  (define v (new text-view% [parent hidden] [doc d] [font (engine-view-font)] [decorated? #t] [resource-dir dir]
                 [fixed-size (cons 1100 800)]))
  (send v render-frame 1100 800 2.0)
  (define (stages at n)
    (send v set-caret! at) (send v show-caret!) (send v render-frame 1100 800 2.0)
    (for/fold ([tr '()] [lay '()] [fr '()] #:result (values (mean tr) (mean lay) (mean fr))) ([i n])
      (define a (now))
      (define s (shared-doc-state d))
      (doc-dispatch! d (make-transaction s #:changes (list (list (send v get-caret) (send v get-caret) "x"))
                                         #:selection (selection-cursor (add1 (send v get-caret)))))
      (define b (now))
      (send v current-layout)
      (send v show-caret!)
      (define c (now))
      (send v render-frame 1100 800 2.0)
      (define e (now))
      (values (cons (- b a) tr) (cons (- c b) lay) (cons (- e c) fr))))
  (define len (editor-state-length s0))
  (define mid-heading (let ([m (regexp-match-positions #rx"\n## [^\n]*" str (quotient (string-length str) 2))]) (if m (- (cdar m) 1) (error "no heading mid-note"))))
  (define mid-para (let ([m (regexp-match-positions #px"\n(?:- )?[A-Za-z][^\n]{30}" str (quotient (string-length str) 2))]) (if m (+ (caar m) 12) (error "no prose line mid-note"))))
  (printf "\n~a: ~a characters, ~a lines; state built in ~a ms\n" label (string-length str)
          (text-line-count (editor-state-text s0)) (~r t-state #:precision 0))
  (define-values (dec-n) (for/sum ([p (state-decorations s0)]) (decoration-set-count (cdr p))))
  (printf "  decorations: ~a\n" dec-n)
  (for ([where (list "at the end" "in a heading, mid-note" "in prose, mid-note")]
        [pos (list len mid-heading mid-para)])
    (define-values (tr lay fr) (stages pos 40))
    (printf "  a keystroke ~a: transaction ~a ms, layout ~a ms, frame at 2x ~a ms\n" where
            (~r tr #:precision 3) (~r lay #:precision 3) (~r fr #:precision 2)))
  ;; the same transaction on a plain-text state, for what the Markdown fields add
  (define p0 (make-engine-state str))
  (define plain (for/list ([i 40]) (define a (now)) (apply-transaction p0 (make-transaction p0 #:changes (list (list mid-para mid-para "x")))) (- (now) a)))
  (define md (for/list ([i 40]) (define s (shared-doc-state d)) (define a (now)) (apply-transaction s (make-transaction s #:changes (list (list mid-para mid-para "x")))) (- (now) a)))
  (printf "  the transaction alone, in prose mid-note: plain text ~a ms, Markdown ~a ms\n" (~r (mean plain) #:precision 3) (~r (mean md) #:precision 3))
  (send v detach!))

;; ---- a shown window ----

(define (run-frames v n step!)
  (define start (now))
  (for/list ([i n])
    (define tick (+ start (* i (/ 1000.0 60))))
    (let wait () (when (< (now) tick) (yield) (wait)))
    (define t (now))
    (step!)
    (send v refresh-now)
    (- (now) t)))

(define (shown label str)
  (collect-garbage) (collect-garbage)
  (printf "\n~a, in a window\n" label)
  (define t0 (now))
  (define d (make-shared-doc (md-state str)))
  (define f (new frame% [label "Rackmac F0 bench"] [width 1100] [height 800] [x 40] [y 40]))
  (define v (new text-view% [parent f] [doc d] [font (engine-view-font)] [decorated? #t] [resource-dir dir]))
  (send f show #t)
  (let loop () (unless (pair? (send v paint-times)) (yield) (sleep 0.001) (loop)))
  (printf "  open: ~a ms (state, window, layout, first paint)\n" (~r (- (now) t0) #:precision 0))
  (define lh (lay-line-h (send v current-layout)))
  (define-values (cw ch) (send v get-client-size))
  (define n (if (< (string-length str) 5000) (min frames 30) frames))
  (printf "  scroll down, 2 rows a frame: ~a\n" (summary (run-frames v n (lambda () (send v scroll-by! (* 2 lh))))))
  (printf "  scroll up, 2 rows a frame: ~a\n" (summary (run-frames v n (lambda () (send v scroll-by! (* -2 lh))))))
  (printf "  scroll down, a page a frame: ~a\n" (summary (run-frames v n (lambda () (send v scroll-by! ch)))))
  (printf "  scroll up, a page a frame: ~a\n" (summary (run-frames v n (lambda () (send v scroll-by! (- ch))))))
  (define len (editor-state-length (shared-doc-state d)))
  (define tj (now)) (send v set-caret! len) (send v show-caret!) (send v refresh-now)
  (printf "  jump to the end and paint: ~a ms\n" (~r (- (now) tj) #:precision 1))
  (printf "  typing at the end: ~a\n" (summary (run-frames v keystrokes (lambda () (send v handle-key! (string-ref "the quick brown fox " (random 20)))))))
  (define h (let ([m (regexp-match-positions #rx"\n## [^\n]*" str (quotient (string-length str) 2))]) (if m (- (cdar m) 1) (error "no heading mid-note"))))
  (send v set-caret! h) (send v show-caret!) (send v refresh-now)
  (printf "  typing in a heading, mid-note: ~a\n" (summary (run-frames v keystrokes (lambda () (send v handle-key! (string-ref "the quick brown fox " (random 20)))))))
  ;; a checkbox: the first one on screen after jumping to the first task
  (define box (let ([m (regexp-match-positions #rx"\n[-*+] \\[[ xX]\\]" str)]) (and m (+ (caar m) 3))))
  (when box
    (send v set-caret! box) (send v show-caret!) (send v refresh-now)
    (define r (for/first ([r (send v visible-rows)] #:when (for/or ([sg (row-segs r)]) (and (eq? (seg-kind sg) 'fold) (= (seg-from sg) box)))) r))
    (define sg (and r (for/first ([sg (row-segs r)] #:when (= (seg-from sg) box)) sg)))
    (when sg
      (printf "  a checkbox clicked: ~a\n"
              (summary (run-frames v (min 60 keystrokes)
                                   (lambda ()
                                     (define r2 (for/first ([r (send v visible-rows)] #:when (for/or ([s (row-segs r)]) (and (eq? (seg-kind s) 'fold) (= (seg-from s) box)))) r))
                                     (send v click-replace! (for/first ([s (row-segs r2)] #:when (= (seg-from s) box)) s))))))))
  (send v detach!)
  (send f show #f))

(define (load-average) (let ([o (open-output-string)]) (parameterize ([current-output-port o]) (system "sysctl -n vm.loadavg")) (string-trim (get-output-string o))))
(printf "Rackmac F0: Markdown in the engine's decorated view, racket/draw through rackmac/ui/gfx.rkt\n")
(printf "load average at the start ~a\n" (load-average))
(printf "Racket ~a ~a; display backing scale ~a\n" (version) (system-type 'vm) (get-display-backing-scale))
(in-process "One page of notes" page)
(in-process "The 300 KB note" note300)
(in-process "The 300 KB note ten times (3 MB)" note3m)
(shown "One page of notes" page)
(shown "The 300 KB note" note300)
(shown "The 300 KB note ten times (3 MB)" note3m)
;; the same with the structure field on paragraphs: what the view and F0's own fields cost, without
;; the Markdown provider's reparse (S2), which F1 inherits
(parameterize ([markdown-structure? #f])
  (in-process "The 3 MB note, structure on paragraphs" note3m)
  (shown "The 3 MB note, structure on paragraphs" note3m))
(printf "\nload average at the end ~a\n" (load-average))
(exit 0)
