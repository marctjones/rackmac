#lang racket/base
;; Spike #425 (epic E22, milestone E22.M2): the slide-capture worker. NOT production code.
;;
;; A `#lang slideshow` file is a program. This worker runs in its own `racket` process, started by
;; rackmac/scribble-build.rkt's `build-scribble` (unchanged; `scribble-worker-path` is pointed here),
;; so the parent's scrubbed environment, wall-clock kill, resident-memory kill and output caps all
;; apply. Same command line and result protocol as rackmac/scribble-worker.rkt:
;;
;;   racket slideshow-worker.rkt <slides.rkt> <out-dir> <seconds> <megabytes> [<read-root> ...]
;;   -> RACKMAC-RESULT (ok "slides.rktd")          ; plus slide-NN.png and thumb-NN.png in out-dir
;;   -> RACKMAC-RESULT (fail <kind> "<message>" "<source>"|#f <line>|#f)
;;
;; How the slides are captured without Slideshow's window: slideshow/slide links its core unit with
;; whatever `current-slideshow-linker` (slideshow/param) holds when it is instantiated. The default
;; links cmdline@ (parses argv, asks the display size) and viewer@ (builds the talk frames). Here, as
;; in slideshow/slides-to-picts.rkt (`get-slides-as-picts`), the linker is replaced by one whose
;; config unit fixes the slide size and whose viewer unit only collects each `sliderec`. Unlike
;; `get-slides-as-picts`, the whole record is kept, so titles and page numbers survive.
;;
;; Inside racket/sandbox the file may read its own folder, the read roots and the collections, and
;; write nothing at all: rendering happens inside the sandbox (the drawers are the file's code) and
;; only PNG bytes come out; this side writes them.

;; Before racket/gui/base loads (slideshow requires it): never bring this process to the front.
(require ffi/unsafe/global)
(void (register-process-global #"Racket-GUI-no-front" #"yes"))

(require racket/sandbox racket/path racket/list racket/string racket/unit racket/class racket/file
         racket/gui/base                              ; attached into the sandbox, never instantiated twice
         racket/draw
         slideshow/sig slideshow/param slideshow/core)

(define result-marker "RACKMAC-RESULT ")
(define slide-w 1024)
(define slide-h 768)
(define thumb-w 256)
(define thumb-h 192)

;; ---- the capture linker (after slideshow/slides-to-picts.rkt) ---------------------------------

(define captured '())                ; (list sliderec margin), newest first
(define linker-calls 0)              ; proves our linker, not the default one, was used

(current-slideshow-linker
 (lambda (core@)
   (set! linker-calls (add1 linker-calls))
   (compound-unit
    (import)
    (export CORE CONFIG VIEWER)
    (link [((CONFIG : config^))
           (unit (import) (export config^)
                 (define base-font-size 32)
                 (define screen-ws #hasheq((#f . 1024) (fullscreen . 1024) (widescreen . 1360)))
                 (define screen-hs #hasheq((#f . 768) (fullscreen . 768) (widescreen . 766)))
                 (define (all v) (for/hasheq ([a (in-hash-keys screen-ws)]) (values a v)))
                 (define use-screen-ws (all slide-w))
                 (define use-screen-hs (all slide-h))
                 (define pixel-scale 1)
                 (define condense? (and (getenv-condense) #t))
                 (define printing? #f)
                 (define smoothing? #t)
                 (define commentary-on-slide? #f))]
          [((CORE : core^)) core@ CONFIG VIEWER]
          [((VIEWER : viewer^))
           (unit (import (prefix c: core^)) (export viewer^)
                 (define (add-talk-slide! s)
                   (set! captured (cons (list s (c:get-margin)) captured)))
                 (define (retract-talk-slide!) (set! captured (cdr captured)))
                 (define (most-recent-talk-slide) (and (pair? captured) (caar captured)))
                 (define set-init-page! void)            ; start-at-recent-slide ends here
                 (define set-use-background-frame! void)
                 (define enable-click-advance! void)
                 (define set-page-numbers-visible! void)
                 (define add-click-region! void)         ; clickback: no clicks in a thumbnail
                 (define add-interactive! void)          ; interactive: would need a frame, ignored
                 (define (set-spotlight-style! #:size [size #f] #:color [color #f]) (void))
                 (define set-allow-new-slides-after-close! void)
                 (define (pict->pre-render-pict p) p)
                 (define done-making-slides void))
           CORE]))))

;; Condense mode ('next steps collapsed) is a worker option here, read before the sandbox exists.
(define condense-flag #f)
(define (getenv-condense) condense-flag)
(define (condense!) (set! condense-flag #t))

;; ---- drawing (runs inside the sandbox) --------------------------------------------------------

;; A slide's drawer at size w x h, scaled from the logical 1024x768 (fullscreen) page, the same
;; arithmetic as get-slides-as-picts (margin added after scaling back).
(define (render-png rec margin w h)
  (define bm (make-bitmap w h #f))
  (define dc (new bitmap-dc% [bitmap bm]))
  (send dc set-smoothing 'smoothed)
  (send dc set-background "white")
  (send dc clear)
  (define xs (/ w slide-w))
  (define ys (/ h slide-h))
  (send dc set-scale xs ys)
  ((sliderec-drawer rec) dc margin margin)
  (send dc set-bitmap #f)
  (define o (open-output-bytes))
  (send bm save-file o 'png)
  (get-output-bytes o))

;; ---- the build --------------------------------------------------------------------------------

(define (now) (current-inexact-milliseconds))

(define (build doc-arg out-arg secs mb read-roots)
  (define doc (simple-form-path doc-arg))
  (define out (simple-form-path out-arg))
  (define-values (dir name _d?) (split-path doc))
  (define no-links
    (make-security-guard (current-security-guard)
                         (lambda (who path modes) (void))
                         (lambda (who host port mode) (void))
                         (lambda (who path target) (error who "Preview does not allow creating links"))))
  (define t0 (now))
  (parameterize ([current-security-guard no-links]
                 [current-directory dir]
                 [sandbox-gui-available #t]                 ; slideshow requires racket/gui/base
                 [sandbox-namespace-specs (list make-gui-namespace 'slideshow/param 'slideshow/core)]
                 [sandbox-output #f]
                 [sandbox-error-output #f]
                 [sandbox-input #f]
                 [sandbox-memory-limit mb]
                 [sandbox-eval-limits (list secs mb)]
                 [sandbox-path-permissions
                  (append `((exists ,(byte-regexp #""))
                            (read ,dir))                    ; no write permission at all
                          (for/list ([r (in-list read-roots)]) `(read ,(simple-form-path r))))])
    (define ev (make-module-evaluator doc))
    (define t-loaded (now))
    (set-step! "drawing")
    (dynamic-wind
     void
     (lambda ()
       (unless (= linker-calls 1)
         (error 'slides "the capture linker was not used (~a calls); refusing to continue" linker-calls))
       (define recs (reverse captured))
       ;; One sandboxed step for all drawing: the file's code runs again here (pict drawers).
       (define pngs
         (call-in-sandbox-context
          ev
          (lambda ()
            (for/list ([r (in-list recs)])
              (cons (render-png (car r) (cadr r) slide-w slide-h)
                    (render-png (car r) (cadr r) thumb-w thumb-h))))))
       (define t-drawn (now))
       (set-step! "writing")
       (define entries
         (for/list ([r (in-list recs)] [p (in-list pngs)] [i (in-naturals 1)])
           (define rec (car r))
           (define big (format "slide-~a.png" (pad i)))
           (define small (format "thumb-~a.png" (pad i)))
           (call-with-output-file (build-path out big) (lambda (o) (write-bytes (car p) o)))
           (call-with-output-file (build-path out small) (lambda (o) (write-bytes (cdr p) o)))
           (list i
                 (let ([t (sliderec-title rec)]) (and (string? t) (cap t 200)))
                 (sliderec-page rec) (sliderec-page-count rec)
                 (sliderec-aspect rec)
                 (and (sliderec-comment rec) #t)
                 big small)))
       (define t-written (now))
       (with-output-to-file (build-path out "slides.rktd")
         (lambda ()
           (write `(slides (count ,(length recs))
                           (size ,slide-w ,slide-h) (thumb ,thumb-w ,thumb-h)
                           (ms (load ,(round (- t-loaded t0))) (draw ,(round (- t-drawn t-loaded)))
                               (write ,(round (- t-written t-drawn))))
                           (entries ,@entries)))
           (newline)))
       (list 'ok "slides.rktd"))
     (lambda () (kill-evaluator ev)))))

(define (pad i) (if (< i 10) (format "0~a" i) (format "~a" i)))
(define (cap s n) (if (> (string-length s) n) (substring s 0 n) s))

;; ---- errors (as rackmac/scribble-worker.rkt) --------------------------------------------------

(define (classify e)
  (cond
    [(and (exn:fail:resource? e) (eq? (exn:fail:resource-resource e) 'time)) 'time]
    [(exn:fail:resource? e) 'memory]
    [(and (exn:fail:sandbox-terminated? e) (eq? (exn:fail:sandbox-terminated-reason e) 'out-of-memory)) 'memory]
    [else 'error]))

;; Which step was running when a failure happened, so a report can say "while drawing".
(define step "loading")
(define (set-step! s) (set! step s))

(define (message e)
  (define raw (format "while ~a: ~a" step (if (exn? e) (exn-message e) (format "~e" e))))
  (cond
    [(and (exn:fail:sandbox-terminated? e) (eq? (exn:fail:sandbox-terminated-reason e) 'exited))
     "the slide file called exit"]
    [else (cap raw 4000)]))

(module+ main
  (define out (current-output-port))
  (define args (vector->list (current-command-line-arguments)))
  (when (and (pair? args) (equal? (car args) "--condense"))
    (condense!)
    (set! args (cdr args)))
  (define result
    (cond
      [(< (length args) 4)
       (list 'fail 'error "usage: slideshow-worker.rkt [--condense] slides.rkt out-dir seconds megabytes [read-root ...]" #f #f)]
      [else
       (with-handlers ([(lambda (e) #t)
                        (lambda (e) (list 'fail (classify e) (message e) #f #f))])
         (build (first args) (second args) (string->number (third args)) (string->number (fourth args))
                (drop args 4)))]))
  (fprintf out "~a~s\n" result-marker result)
  (flush-output out)
  (exit 0))
