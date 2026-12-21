#lang racket/base
;; Lens laws as one property-test helper (docs/TEXT-FIRST-SURFACES-DESIGN.md §2.2, §9). Three
;; suites state the same laws, so they share this rather than three generators and three ways of
;; reporting a seed: the settings language's round trip (the app's tests), the .docx core's
;; operations (rackmac-docx, rd-ops) and the Docling model's sync (dl-sync). A tiny package of its
;; own, needing only racket/base, so none of them depends on another library to use it.
;;
;; A lens here is a source (a file's text, a document model), a view of it (the objects a grammar
;; parses, the editor's text and runs), `get` from source to view, and `put`, which applies one
;; edit of the view to the source. For each of `runs` random sources and up to `steps` random
;; edits in sequence, it checks:
;;
;;   determinism  get twice gives the same view
;;   get-put      an edit that changes nothing (#:identity) leaves the source exactly as it was
;;   put-get      get after put is what the edit was meant to do (#:expect)
;;   undo         undoing the edit (#:undo) gives back the old source
;;   locality     the edit changed nothing it should not have (#:untouched)
;;
;; It returns the failures instead of raising, so a caller asserts `(null? failures)` in its own
;; rackunit tests; each failure carries the seed, the run and the step that reproduce it.
(require racket/contract/base)
(provide (struct-out lens-failure)
         (contract-out
          [lens-laws (listof symbol?)]
          [lens-failure->string (-> lens-failure? string?)]
          [lens-law-failures
           (->* (#:seed exact-integer?
                 #:source (-> pseudo-random-generator? any/c)
                 #:edit (-> pseudo-random-generator? any/c any/c)
                 #:get (-> any/c any/c) #:put (-> any/c any/c any/c) #:expect (-> any/c any/c any/c))
                (#:runs exact-nonnegative-integer? #:steps exact-nonnegative-integer?
                 #:view=? (-> any/c any/c any/c) #:source=? (-> any/c any/c any/c)
                 #:identity (or/c #f (-> any/c any/c)) #:undo (or/c #f (-> any/c any/c any/c))
                 #:untouched (or/c #f (-> any/c any/c any/c any/c))
                 #:limit exact-positive-integer?)
                (listof lens-failure?))]))

(define lens-laws '(determinism get-put put-get undo locality round-trip exception))  ; round-trip: state.rkt

;; law: one of lens-laws. seed, run, step: what reproduces it. source, edit: the source before the
;; step and the edit (or #f). detail: a sentence.
(struct lens-failure (law seed run step source edit detail) #:transparent)

(define (lens-failure->string f)
  (format "~a at seed ~a, run ~a, step ~a: ~a\n  source: ~e\n  edit: ~e"
          (lens-failure-law f) (lens-failure-seed f) (lens-failure-run f) (lens-failure-step f)
          (lens-failure-detail f) (lens-failure-source f) (lens-failure-edit f)))

;; source: rng -> a random source. edit: rng view -> a random edit of the view, or #f to end the
;; sequence. get: source -> view. put: source edit -> source. expect: view edit -> view.
;; identity: view -> an edit that changes nothing, or #f to skip get-put. undo: source-after edit ->
;; source, or #f. untouched: source-before source-after edit -> boolean, or #f.
(define (lens-law-failures #:seed seed #:runs [runs 1000] #:steps [steps 10]
                           #:source make-source #:edit make-edit
                           #:get get #:put put #:expect expect
                           #:view=? [view=? equal?] #:source=? [source=? equal?]
                           #:identity [identity #f] #:undo [undo #f] #:untouched [untouched #f]
                           #:limit [limit 10])
  (define rng (make-pseudo-random-generator))
  (parameterize ([current-pseudo-random-generator rng]) (random-seed seed))
  (define failures '())
  (define (fail! law run step src e detail)
    (set! failures (cons (lens-failure law seed run step src e detail) failures)))
  (let/ec stop
    (for ([run (in-range runs)])
      (let loop ([s (make-source rng)] [step 0])
        (when (>= (length failures) limit) (stop (void)))
        (when (< step steps)
          (define next
            (with-handlers ([exn:fail? (lambda (x) (fail! 'exception run step s #f (exn-message x)) #f)])
              (define v (get s))
              (unless (view=? v (get s)) (fail! 'determinism run step s #f "get gave two different views"))
              (when identity
                (define i (identity v))
                (unless (source=? (put s i) s)
                  (fail! 'get-put run step s i "an edit that changes nothing changed the source")))
              (define e (make-edit rng v))
              (and e
                   (let ([s2 (put s e)])
                     (unless (view=? (get s2) (expect v e))
                       (fail! 'put-get run step s e "get after put is not what the edit was meant to do"))
                     (when (and undo (not (source=? (undo s2 e) s)))
                       (fail! 'undo run step s e "undoing the edit did not give back the old source"))
                     (when (and untouched (not (untouched s s2 e)))
                       (fail! 'locality run step s e "the edit changed something it should not have"))
                     s2))))
          (when next (loop next (add1 step)))))))
  (reverse failures))
