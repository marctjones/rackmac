#lang racket/base
;; The laws of a state lens and of a format's reader and writer (rackmac#727; design "Format libraries,
;; shared models, one editor per model", layer 1). main.rkt's lens-law-failures checks a lens whose put
;; applies one edit; a format library's lens to a shared model (rackmac-flow's flow-lens) is a state
;; lens instead: get reads the whole tree, put takes the original tree and a whole edited view.
;;
;;   get-put     put of an unedited get gives the original tree back (tree=?, equal? by default: the
;;               tree, not only its bytes)
;;   put-get     get after put gives the edited view back (view=?), for edits the lens can show
;;   determinism get twice gives the same view
;;   round-trip  read then write gives the file's bytes back exactly
;;
;; Both return failures instead of raising, as lens-law-failures does, with the seed, the corpus
;; entry (as `run`) and the edit's number (as `step`) that reproduce each.
(require racket/contract/base "main.rkt")

(provide
 (contract-out
  [state-lens-law-failures
   (->* (#:corpus list? #:get (-> any/c any/c) #:put (-> any/c any/c any/c))
        (#:edit (or/c #f (-> pseudo-random-generator? any/c any/c))
         #:seed exact-integer? #:edits exact-nonnegative-integer?
         #:view=? (-> any/c any/c any/c) #:tree=? (-> any/c any/c any/c)
         #:limit exact-positive-integer?)
        (listof lens-failure?))]
  [round-trip-failures
   (->* (#:corpus (listof (cons/c any/c bytes?)) #:read (-> bytes? any/c) #:write (-> any/c bytes?))
        (#:same? (-> bytes? bytes? any/c) #:limit exact-positive-integer?)
        (listof lens-failure?))]))

;; corpus: trees. edit: rng view -> an edited view the lens can show, or #f for none this time.
(define (state-lens-law-failures #:corpus corpus #:get get #:put put #:edit [make-edit #f]
                                 #:seed [seed 0] #:edits [edits 20]
                                 #:view=? [view=? equal?] #:tree=? [tree=? equal?] #:limit [limit 10])
  (define rng (make-pseudo-random-generator))
  (parameterize ([current-pseudo-random-generator rng]) (random-seed seed))
  (define failures '())
  (define (fail! law run step t e detail)
    (set! failures (cons (lens-failure law seed run step t e detail) failures)))
  (let/ec stop
    (for ([t (in-list corpus)] [run (in-naturals)])
      (define (check! step thunk)
        (when (>= (length failures) limit) (stop (void)))
        (with-handlers ([exn:fail? (lambda (x) (fail! 'exception run step t #f (exn-message x)))]) (thunk)))
      (check! 0 (lambda ()
                  (define v (get t))
                  (unless (view=? v (get t)) (fail! 'determinism run 0 t #f "get gave two different views"))
                  (unless (tree=? (put t v) t)
                    (fail! 'get-put run 0 t #f "put of an unedited get did not give the original tree back"))))
      (when make-edit
        (for ([step (in-range 1 (add1 edits))])
          (check! step (lambda ()
                         (define v2 (make-edit rng (get t)))
                         (when v2
                           (unless (view=? (get (put t v2)) v2)
                             (fail! 'put-get run step t v2 "get after put is not the edited view")))))))))
  (reverse failures))

;; corpus: (name . bytes) pairs; a failure's source is the name. same?: whether the bytes written are
;; the bytes read; equal? unless a format says what else it keeps (and why, with its issue).
(define (round-trip-failures #:corpus corpus #:read read #:write write #:same? [same? equal?] #:limit [limit 10])
  (for/fold ([acc '()] #:result (reverse acc)) ([entry (in-list corpus)] [run (in-naturals)]
                                                #:break (>= (length acc) limit))
    (define bs (cdr entry))
    (define out (with-handlers ([exn:fail? (lambda (x) x)]) (write (read bs))))
    (cond
      [(exn? out) (cons (lens-failure 'exception 0 run 0 (car entry) #f (exn-message out)) acc)]
      [(same? bs out) acc]
      [else (cons (lens-failure 'round-trip 0 run 0 (car entry) #f
                                (format "read then write changed the bytes (~a in, ~a out)" (bytes-length bs) (bytes-length out)))
                  acc)])))
