#lang racket/base
;; The spell-check worker (docs/TEXT-ENGINE-DESIGN.md §8 Phase 3, step 4): one Racket thread that
;; checks regions of an immutable text (a rackmac-text rope, an editor-state's text) and posts what it
;; finds in batches. It reads the text with no lock: nothing can change a rope. It never touches a
;; state, a view or the GUI; `post!` (from the caller, rackmac/spell-engine.rkt) carries each batch
;; to the GUI thread, which maps it forward through the edits made meanwhile (spell-marks.rkt).
;;
;; A Racket thread is not an OS thread: Racket preempts it at safe points, so the GUI thread runs
;; between any two of its steps, but a foreign call runs to its end first, and macOS's checker
;; (spell-mac.rkt) runs each call atomically. So the text goes to the checker in chunks of whole
;; lines, about `chunk-size` characters (a few milliseconds of the system checker), with a yield
;; between them: a check of a whole long document never holds the GUI thread for more than one chunk.
(require "../../text-lib.rkt")
(provide (struct-out spell-job) make-spell-job submit-spell-job! cancel-spell-job! spell-job-done?
         run-spell-check spell-worker-thread chunk-size)

;; text: a rackmac-text text. regions: sorted (from . to) to check. misspellings: string -> list of
;; (start . end) (the checker, captured on the GUI thread when the job was made). mask: string ->
;; string of the same length, blanking what must not be checked (spell-checker.rkt's
;; check-text-mask). ignored?: word -> boolean. post!: (regions ranges final?) -> any, called on the
;; worker's thread: regions it has checked, the misspellings in them (offsets in the text), and
;; whether this is the job's last batch. cancelled: a box, #t to stop at the next chunk.
;; done: a semaphore posted once the last batch is posted.
(struct spell-job (text regions misspellings mask ignored? post! cancelled done))
(define (make-spell-job text regions #:misspellings misspellings #:mask [mask (lambda (s) s)]
                        #:ignored? [ignored? (lambda (w) #f)] #:post! post!)
  (spell-job text regions misspellings mask ignored? post! (box #f) (make-semaphore 0)))

(define chunk-size 1000)
(define batch-ms 50)

;; The chunks of region [from, to) of text t: each ends at a line break (or, for a line longer than
;; chunk-size, at a space) so no word is cut, as (from . to).
(define (chunks t from to)
  (let loop ([pos from] [acc '()])
    (cond
      [(>= pos to) (reverse acc)]
      [else
       (define end (min to (+ pos chunk-size)))
       (define cut
         (if (= end to)
             end
             (let* ([s (text-ref-string t pos end)]
                    [nl (for/last ([i (in-range (string-length s))] #:when (char=? (string-ref s i) #\newline)) i)]
                    [sp (or nl (for/last ([i (in-range (string-length s))] #:when (char-whitespace? (string-ref s i))) i))])
               (if (and sp (> sp 0)) (+ pos sp 1) end))))
       (loop cut (cons (cons pos cut) acc))])))

;; Checks the job's regions, a chunk at a time, posting a batch about every batch-ms and the last
;; one at the end (also when cancelled or when the checker raises: the job always ends). Runs in
;; the calling thread: the worker's, or the GUI thread's for Check Document Now.
;; mask takes the chunk and the chunk's offset in the text (a one-argument mask ignores it).
(define (mask-chunk mask s start)
  (if (procedure-arity-includes? mask 2) (mask s start) (mask s)))

(define (run-spell-check job #:yield? [yield? #t])
  (define t (spell-job-text job))
  (define post! (spell-job-post! job))
  (define done-regions '())
  (define found '())
  (define t0 (current-inexact-milliseconds))
  (define (flush! final?)
    (post! (reverse done-regions) (reverse found) final?)
    (set! done-regions '()) (set! found '())
    (set! t0 (current-inexact-milliseconds)))
  (with-handlers ([exn:fail? (lambda (e)
                               (log-error "spell check: ~a" (exn-message e))
                               (flush! #t))])
    (let/ec stop
      (for* ([r (in-list (spell-job-regions job))]
             [c (in-list (chunks t (car r) (cdr r)))])
        (when (unbox (spell-job-cancelled job)) (stop (void)))
        (define s (text-ref-string t (car c) (cdr c)))
        (for ([m (in-list ((spell-job-misspellings job) (mask-chunk (spell-job-mask job) s (car c))))]
              #:unless ((spell-job-ignored? job) (substring s (car m) (cdr m))))
          (set! found (cons (cons (+ (car c) (car m)) (+ (car c) (cdr m))) found)))
        (set! done-regions (if (and (pair? done-regions) (= (cdr (car done-regions)) (car c)))
                               (cons (cons (car (car done-regions)) (cdr c)) (cdr done-regions))
                               (cons c done-regions)))
        (when (> (- (current-inexact-milliseconds) t0) batch-ms) (flush! #f))
        (when yield? (sleep 0))))
    ;; empty regions (an empty line) were checked too: nothing in them
    (for ([r (in-list (spell-job-regions job))] #:when (= (car r) (cdr r)))
      (set! done-regions (cons r done-regions)))
    (flush! #t))
  (semaphore-post (spell-job-done job)))

;; ---- the worker thread -----------------------------------------------------------------------------

(define worker #f)
(define (spell-worker-thread)
  (unless (and worker (not (thread-dead? worker)))
    (set! worker (thread (lambda () (let loop () (run-spell-check (thread-receive)) (loop))))))
  worker)

;; Hands the job to the worker; returns at once.
(define (submit-spell-job! job) (thread-send (spell-worker-thread) job) job)
(define (cancel-spell-job! job) (set-box! (spell-job-cancelled job) #t))
(define (spell-job-done? job) (and (sync/timeout 0 (semaphore-peek-evt (spell-job-done job))) #t))
