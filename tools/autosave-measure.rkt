#lang racket/base
;; How long the GUI thread waits while an engine tab's automatic backup is written
;; (docs/TEXT-ENGINE-DESIGN.md §8 Phase 3 item 4, whose write-up records the numbers; S5, large files,
;; reuses it). No window: an engine tab opened headless, as tests/recovery-worker.rkt does.
;;
;;   racket tools/autosave-measure.rkt [MB] [RUNS]        (default 100 MB, 3 runs)
;;
;; For each run it reports:
;; - today: what a synchronous backup of the tab costs the calling thread (the text flattened and
;;   encoded as the file is, as buffer.rkt's backup-contents did for an engine tab, and written);
;; - worker: rackmac/recovery.rkt's autosave-buffer! on the real tab: how long the call holds the GUI
;;   thread, how long the worker takes, and the longest gap between the GUI thread's turns meanwhile
;;   (a loop of 1 ms sleep/yield standing in for the event loop), with the collector's share;
;; - place: what handing the same text to a place costs the sender, the whole string at once (a
;;   place gets a copy: a rope cannot cross a place channel shared).
;; The pass criterion, set before measuring: the longest gap stays under one frame at 60 Hz (16 ms).
(require racket/class racket/gui/base racket/file racket/place racket/runtime-path racket/string
         "../rackmac/no-front.rkt")
(void (enable-no-front!))

(module echo racket/base
  (require racket/place)
  (provide main)
  (define (main ch)
    (let loop ()
      (define m (place-channel-get ch))
      (place-channel-put ch (string-length m))
      (loop))))

(define-runtime-path here "autosave-measure.rkt")

(module+ main
  (define home (make-temporary-file "autosave-measure~a" 'directory))
  (void (putenv "RACKMAC_HOME" (path->string home)))
  (define args (current-command-line-arguments))
  (define mb (if (> (vector-length args) 0) (string->number (vector-ref args 0)) 100))
  (define runs (if (> (vector-length args) 1) (string->number (vector-ref args 1)) 3))
  (define editor (dynamic-require (build-path here 'up 'up "rackmac" "editor.rkt") 'open-file!))
  (define autosave-buffer! (dynamic-require (build-path here 'up 'up "rackmac" "recovery.rkt") 'autosave-buffer!))
  (define in-flight? (dynamic-require (build-path here 'up 'up "rackmac" "recovery.rkt") 'autosave-in-flight?))
  (define setting-set! (dynamic-require (build-path here 'up 'up "rackmac" "settings.rkt") 'setting-set!))
  (dynamic-require (build-path here 'up 'up "rackmac" "lang-plain-text.rkt") #f)
  (dynamic-require (build-path here 'up 'up "rackmac" "ext" "markdown" "lang-markdown-engine.rkt") #f)   ; it opens a note: Markdown's Language
  (define engine-document-of (dynamic-require (build-path here 'up 'up "rackmac" "text-engine" "document.rkt") 'engine-document-of))
  (setting-set! 'autosave-interval 30 #:save? #f)

  (define line "Lorem ipsum dolor sit amet, café naïve — 契約書 consectetur adipiscing elit sed do.\n")
  (define file (build-path home "big.txt"))
  (call-with-output-file file
    (lambda (o) (let loop () (when (< (file-position o) (* mb 1000000)) (write-string line o) (loop)))))
  (define t-open (current-inexact-milliseconds))
  (define b (editor file))
  (define d (engine-document-of b))
  (unless d (error 'autosave-measure "the file did not open in the new engine"))
  (send d insert "x")
  (printf "~a MB file opened in the engine in ~a ms (~a characters)\n" mb
          (round (- (current-inexact-milliseconds) t-open)) (send d text-length))

  (define (ms since) (round (- (current-inexact-milliseconds) since)))
  (define p (dynamic-place `(submod ,here echo) 'main))
  (for ([run (in-range runs)])
    (collect-garbage)
    ;; today: flatten and encode the whole text on the calling thread, and write it
    (define t0 (current-inexact-milliseconds))
    (define bs (send b file-bytes))
    (call-with-output-file (build-path home "today.bin") (lambda (o) (write-bytes bs o)) #:exists 'truncate)
    (define today (ms t0))
    (set! bs #f)
    (collect-garbage)
    ;; the worker
    (define gc0 (current-gc-milliseconds))
    (define t1 (current-inexact-milliseconds))
    (autosave-buffer! b)
    (define call (ms t1))
    (define gaps
      (let loop ([last (current-inexact-milliseconds)] [acc '()])
        (cond
          [(in-flight? b)
           (sleep/yield 0.001)
           (define now (current-inexact-milliseconds))
           (loop now (cons (- now last) acc))]
          [else acc])))
    (define total (ms t1))
    (define gc (- (current-gc-milliseconds) gc0))
    (define sorted (sort gaps >))
    (define (pct q) (if (null? sorted) 0 (round (list-ref sorted (min (sub1 (length sorted)) (quotient (length sorted) q))))))
    ;; a place: the sender's cost of handing over the flattened text
    (define s (send d document-text))
    (collect-garbage)
    (define t2 (current-inexact-milliseconds))
    (place-channel-put p s)
    (define put (ms t2))
    (place-channel-get p)
    (printf "run ~a: today ~a ms on the GUI thread | worker: call ~a ms, done in ~a ms, longest gap ~a ms (99th pct ~a ms, ~a turns), gc ~a ms | place: put ~a ms on the sender\n"
            (add1 run) today call total (pct 1000000) (pct 100) (length gaps) gc put))
  (place-kill p)
  (delete-directory/files home))
