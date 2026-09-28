#lang racket/base
;; Spike #425 (epic E22, milestone E22.M2): capture a `#lang slideshow` file's slides as bitmaps,
;; without Slideshow's window. NOT production code. Write-up: docs/spikes/slideshow-capture.md.
;;
;;   racket docs/spikes/slideshow-capture.rkt            ; every check (about 20 s); KEEP=1 keeps the PNGs
;;   racket docs/spikes/slideshow-capture.rkt FILE.rkt   ; capture one file, print where the PNGs are
;;
;; This process never loads racket/gui and never opens a window. Each slide file is run by
;; docs/spikes/slideshow-worker.rkt in a separate `racket` process, started through the real
;; rackmac/scribble-build.rkt `build-scribble` (unchanged): only `scribble-worker-path` is pointed at
;; the slide worker. So the scrubbed environment, wall-clock kill, memory kill and capped output
;; being tested are the production ones. Prints one PASS/FAIL line per check; exits 0 only if all pass.
(require racket/file racket/list racket/string racket/port racket/system racket/runtime-path
         racket/class racket/draw
         (file "../../rackmac/scribble-build.rkt"))

(define-runtime-path worker "slideshow-worker.rkt")
(define-runtime-path samples "slideshow-samples")

(define failures 0)
(define (check name ok? [note ""])
  (unless ok? (set! failures (add1 failures)))
  (printf "~a ~a~a\n" (if ok? "PASS" "FAIL") name (if (equal? note "") "" (format "  (~a)" note))))
(define (note fmt . args) (printf "     ~a\n" (apply format fmt args)))

;; Runs the worker on `file` through build-scribble. Returns (values result wall-ms).
(define made-dirs (quote ()))
(define (capture file #:secs [secs 30] #:mb [mb 512])
  (define t0 (current-inexact-milliseconds))
  (define r (parameterize ([scribble-worker-path worker])
              (build-scribble file #:time-limit secs #:memory-limit mb)))
  (when (scribble-built? r) (set! made-dirs (cons (scribble-built-dir r) made-dirs)))
  (values r (round (- (current-inexact-milliseconds) t0))))

;; The worker's index, read as data only (same guards as the parent's result line).
(define (read-index dir)
  (with-input-from-file (build-path dir "slides.rktd")
    (lambda ()
      (parameterize ([read-accept-reader #f] [read-accept-lang #f] [read-accept-compiled #f])
        (read)))))
(define (index-field idx key) (cdr (assq key (cdr idx))))
(define (entries idx) (index-field idx 'entries))
(define (titles idx) (map second (entries idx)))

(define (png-size path)
  (define bm (read-bitmap path 'png))
  (values (send bm get-width) (send bm get-height) bm))

;; Counts pixels matching `pred` on a coarse grid (every 4th pixel).
(define (count-pixels bm pred)
  (define w (send bm get-width))
  (define h (send bm get-height))
  (define buf (make-bytes (* 4 w h)))
  (send bm get-argb-pixels 0 0 w h buf)
  (for*/sum ([y (in-range 0 h 4)] [x (in-range 0 w 4)])
    (define i (* 4 (+ x (* y w))))
    (if (pred (bytes-ref buf (+ i 1)) (bytes-ref buf (+ i 2)) (bytes-ref buf (+ i 3))) 1 0)))
(define (non-white bm) (count-pixels bm (lambda (r g b) (< (+ r g b) 600))))

(define (sample name) (build-path samples name))
(define (probe name) (build-path samples "probes" name))

(define (worker-processes)
  (define out (with-output-to-string (lambda () (system "/usr/bin/pgrep -f slideshow-worker.rkt"))))
  (filter (lambda (s) (not (string=? s ""))) (string-split out "\n")))

;; ---- checks ----------------------------------------------------------------------------------

(define (check-sample file expected-count expected-titles)
  (define-values (r ms) (capture (sample file)))
  (cond
    [(scribble-built? r)
     (define dir (scribble-built-dir r))
     (define idx (read-index dir))
     (define es (entries idx))
     (check (format "~a: ~a slides" file expected-count) (= (length es) expected-count)
            (format "got ~a, ~a ms wall, worker ~s" (length es) ms (index-field idx 'ms)))
     (check (format "~a: titles" file) (equal? (titles idx) expected-titles) (format "~s" (titles idx)))
     (define sizes-ok?
       (for/and ([e (in-list es)])
         (define-values (w h bm) (png-size (build-path dir (seventh e))))
         (define-values (tw th tbm) (png-size (build-path dir (eighth e))))
         (and (= w 1024) (= h 768) (= tw 256) (= th 192)
              (> (non-white bm) 50) (> (non-white tbm) 5))))
     (check (format "~a: every slide 1024x768 and a 256x192 thumbnail, both drawn (not blank)" file) sizes-ok?)
     (note "output: ~a" dir)
     r]
    [else (check (format "~a: captured" file) #f (format "~s" r)) r]))

(define (run-all)
  (define before (worker-processes))

  ;; 1. The two samples.
  (check-sample "text-and-images.rkt" 4
                '("Rackmac Slides" "A paragraph and an image" "Shapes and colour" #f))
  (define r2
    (check-sample "items-and-columns.rkt" 9
                  '("Agenda" "Build-up" "Build-up" "Build-up" "Two columns" "Alternatives" "Alternatives"
                    "Custom assembler" "Closing (named)")))
  (when (scribble-built? r2)
    (define dir (scribble-built-dir r2))
    (define e (list-ref (entries (read-index dir)) 7))
    (define-values (w h bm) (png-size (build-path dir (seventh e))))
    (define red (count-pixels bm (lambda (r g b) (and (> r 200) (< g 60) (< b 60)))))
    (check "items-and-columns.rkt: the file's own current-slide-assembler is honoured (red title)" (> red 20)
           (format "~a red samples" red)))

  ;; 2. Timing: the 20-slide file, three runs, each a fresh process (as a preview would be).
  (define runs
    (for/list ([i 3])
      (define-values (r ms) (capture (sample "twenty.rkt")))
      (and (scribble-built? r)
           (let ([idx (read-index (scribble-built-dir r))])
             (list ms (length (entries idx)) (index-field idx 'ms))))))
  (check "twenty.rkt: 20 slides, 3 runs" (and (andmap values runs) (andmap (lambda (x) (= 20 (second x))) runs)))
  (for ([x runs] #:when x) (note "wall ~a ms (process start to result); inside worker ~s" (first x) (third x)))

  ;; 3. Safety, through the real parent: a secret in this process's environment, then the probes.
  (putenv "RACKMAC_SPIKE_SECRET" "hunter2")
  (define-values (rr rms) (capture (probe "reach.rkt") #:secs 10))
  (cond
    [(scribble-built? rr)
     (define idx (read-index (scribble-built-dir rr)))
     (define ts (titles idx))
     (for ([t (in-list ts)] #:unless (equal? t "draw-time probe")) (note "~a" t))
     (check "probe: environment secret not visible" (member "env: no secret" ts))
     (check "probe: load-time writes, reads outside, network, subprocess, ffi all blocked"
            (for/and ([t (in-list ts)]) (not (regexp-match? #rx"ALLOWED|hunter2" t))))
     (define-values (w h bm) (png-size (build-path (scribble-built-dir rr) (seventh (last (entries idx))))))
     (define green (count-pixels bm (lambda (r g b) (and (< r 30) (> g 225) (< b 30)))))
     (define red (count-pixels bm (lambda (r g b) (and (> r 225) (< g 30) (< b 30)))))
     (check "probe: draw-time network, read and write blocked (drawer painted green, not red)"
            (and (> green 100) (zero? red)) (format "green ~a, red ~a" green red))]
    [else (check "probe: reach.rkt captured" #f (format "~s" rr))])
  (check "probe: nothing written beside the slide file"
         (not (or (file-exists? (probe "written-by-probe.txt")) (file-exists? (probe "written-at-draw.txt")))))

  (define (expect-failure file kind secs [rx #rx""])
    (define-values (r ms) (capture (probe file) #:secs secs #:mb 256))
    (check (format "probe: ~a stops with ~a" file kind)
           (and (scribble-failed? r) (eq? (scribble-failed-kind r) kind)
                (regexp-match? rx (scribble-failed-message r)))
           (format "~a ms; ~a" ms (if (scribble-failed? r)
                                     (format "~a: ~a" (scribble-failed-kind r)
                                             (let ([m (scribble-failed-message r)])
                                               (if (> (string-length m) 120) (substring m 0 120) m)))
                                     "built?!"))))
  (expect-failure "loop.rkt" (quote time) 5 #rx"while loading")
  (expect-failure "loop-in-draw.rkt" (quote time) 5 #rx"while drawing")
  (expect-failure "alloc.rkt" 'memory 30)
  (expect-failure "exit.rkt" 'error 5)

  ;; 4. Nothing left running.
  (define after (worker-processes))
  (check "no worker process left running" (equal? after before) (format "before ~a, after ~a" before after))
  (unless (getenv "KEEP") (for ([d made-dirs]) (delete-directory/files d #:must-exist? #f)))
  (printf "~a\n" (if (zero? failures) "ALL PASS" (format "~a FAILED" failures)))
  (exit (if (zero? failures) 0 1)))

(module+ main
  (define args (vector->list (current-command-line-arguments)))
  (cond
    [(null? args) (run-all)]
    [else
     (define-values (r ms) (capture (car args)))
     (printf "~a ms\n~s\n" ms r)
     (when (scribble-built? r)
       (for ([e (entries (read-index (scribble-built-dir r)))]) (printf "  ~s\n" e)))]))
