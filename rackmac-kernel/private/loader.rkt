#lang racket/base
;; Loading a part (docs/REDESIGN.md §3.3): its manifest is read as data, its compartment and grants are made, and only then
;; is anything of it compiled or run.
(require racket/match
         "ambient.rkt" "apart.rkt" "compartment.rkt" "errors.rkt" "grant.rkt" "home.rkt" "invoker.rkt" "kernel-file.rkt" "kernel-file-now.rkt" "log.rkt" "owning.rkt" "permission.rkt" "part.rkt" "places.rkt" "register.rkt" "trying.rkt")
(provide load-part! load-source! compile-shipped! part? part-declaration part-hash part-owner part-started part-ended? call-part end-part!)

;; written: its manifest and modules, as they were read. started: what the part's `start` returned. A procedure in that is
;; owned, and runs as the part whoever calls it; call-part gives it another deadline.
(struct part (written compartment started) #:authentic
  #:property prop:custom-write (lambda (p port mode) (fprintf port "#<~a>" (owner-id (part-owner p)))))
(define (part-declaration p) (part-source-manifest (part-written p)))
(define (part-hash p) (part-source-hash (part-written p)))
(define (part-owner p) (compartment-owner (part-compartment p)))
(define (part-ended? p) (owner-ended? (part-owner p)))
;; Its undo actions run, its entries go, and its threads end.
(define (end-part! p) (unload-owner! (part-owner p)))

;; path: a part's folder, or one module. kept-in: a folder that no part can write, where its compiled form is kept, or #f.
;; from: where it came from, which only orders its entries among others'. approval: what the person, or Rackmac for a shipped
;; part, approved for this very content (kernel-file.rkt), or #f. The part is given what it asks for and the approval names,
;; as a hash from each request to its grant. Compiling is charged to the part but is not behind its guard, which would
;; refuse the expander its libraries. Running it is.
(define (load-part! path #:from [from 'installed] #:approval [approval #f] #:limits [limits default-limits] #:kept-in [folder #f] #:again [again void])
  (define full (simplify-path (path->complete-path path)))
  (load-source! full (read-part-source full) #:from from #:approval approval #:limits limits #:kept-in folder #:again again))

;; Where a part comes from. Once the kernel's home is said it is the folder that tells which parts are shipped, and not whoever
;; loads one; and in safe mode there are no others.
(define (origin path from)
  (define h (current-home))
  (cond [(not h) from]
        [(below? path (home-shipped h)) 'shipped]
        [(eq? from 'shipped) (raise-refused "~a is not among the shipped parts" path)]
        [(home-safe? h) (raise-refused "~a is not loaded: Rackmac is in safe mode" path)]
        [else from]))

;; written: the part at that complete path, as it was read. again: loads it once more, for when the person has to allow something that its start uses. changeable?: that one of Rackmac's own is loaded as one of the person's is, so that its functions can be gone round.
(define (load-source! path written #:from [said 'installed] #:changeable? [changeable? #f] #:approval [approval #f] #:limits [limits default-limits] #:kept-in [kept-in #f] #:again [again void])
  (when (held? (current-owner)) (raise-refused "~a may not load a part" (owner-id (current-owner))))
  (define from (origin path said))
  (define folder (or kept-in (let ([h (current-home)]) (and h (home-kept h)))))
  (define manifest (part-source-manifest written))
  (define id (part-manifest-id manifest))
  (when (turned-off? id) (raise-refused "~a is turned off, because it failed too often" id))
  (when (and approval (not (equal? (approval-hash approval) (part-source-hash written))))
    (raise-refused "~a has changed since it was approved" id))
  (define own? (and approval (current-home) (not (eq? from 'shipped)) (let ([its (own-part-in (home-kernel-file) written path)]) (and its (owned-known? its written)))))
  (define asked (all-requests written own?))
  ;; A shipped part came with Rackmac, in a folder that no part can write, so its manifest is its approval.
  (define approved (cond [approval (approval-grants approval)]
                         [(and (eq? from 'shipped) (current-home)) asked]
                         [else '()]))
  (define given (filter (lambda (q) (member q approved)) asked))
  (check-name-is-free manifest path from given)
  (define apart? (and (current-home) (not (eq? from 'shipped)) (runs-apart? (part-manifest-compartment manifest) own? approved)))
  (check-place manifest apart? given)
  (define libraries (if apart? (hasheq) (part-libraries written given)))
  ;; Only with the grant (full) may a part be written in another language than the part language, which is what holds it to its list.
  (define ordinary? (and (not apart?) (member '(full) given) (ordinary-part? written)))
  (define load-ms (limits-load-ms limits))     ; for starting it, and for compiling the first of it
  (define live? (or changeable? (not (eq? from 'shipped))))   ; its definitions can be changed while it runs, and an error names its line
  (define ours? (and (current-home) (eq? from 'shipped) (not live?)))
  (define kept (and (not ordinary?) (not apart?)
                    (or (and (eq? from 'shipped) (current-home) (kept-part (compiled-folder (home-shipped (current-home))) written libraries #:live? live?))
                        (and folder (kept-part folder written libraries #:live? live?)))))
  (define space (or (and kept ours? (shared-space written libraries))
                    ((if ordinary? ordinary-space part-space) libraries)))
  (define c (make-compartment id path space limits #:from from #:asked asked #:approved approved #:asks? (and (current-home) (not (eq? from 'shipped))) #:own? own?))
  (define o (compartment-owner c))
  (add-owner! o)
  (when (and live? (not apart?)) (keep-written! o written))
  (with-handlers ([(lambda (_) #t) (lambda (e) (unload! o) (raise e))])   ; stopped or failed half-way: nothing of it stays
    (cond
      [(or apart? ordinary?) (void)]
      [kept (declare-part! kept (compartment-space c))]
      [else
       (define forms (call-on-account c (lambda () (compile-part written (compartment-space c) #:live? live?)) #:deadline-ms (* load-ms (size-factor written)) #:subject 'compile))
       (when folder (keep-or-say! folder written libraries forms live?))])
    (define (enter thunk) (call-in-compartment c thunk #:deadline-ms load-ms #:subject 'start))
    (define (start) ((if ordinary? (start-of-ordinary written path #:live? live?) (start-of written)) (owner-grants o)))
    (unless (eq? from 'shipped) (forget-for-now! id))
    (define started (call-starting id again (lambda () (if apart? ((starts-apart) o path (part-source-hash written) given enter) (enter start)))))
    (spend! id)
    (when (and (current-home) (not (eq? from 'shipped))) (tell-of-load! id given own?))
    (part written c started)))

;; Whether the part can run where it is to run.
(define (check-place manifest apart? given)
  (define id (part-manifest-id manifest))
  (define lacking (if apart? (lacks-apart given) '()))
  (cond
    [(pair? lacking) (raise-refused "~a asks for what only a part inside Rackmac can have: ~a" id lacking)]
    [(eq? (part-manifest-compartment manifest) 'place) (raise-refused "~a asks for a place, and there are none for parts yet" id)]
    [(and (eq? (part-manifest-compartment manifest) 'process) (not apart?)) (raise-refused "~a asks for a program of its own, and there is none: ~a" id (or (apart-problem) "it cannot have one"))]))

;; Compiling takes as long as there is source, and the person allowed all of it, so it may take the limit once more for each 100 kB. A large part would not load on a slow computer
;; otherwise (rackmac #1023, #1069), and a macro that never ends is still ended.
(define (size-factor written)
  (add1 (/ (for/sum ([content (in-hash-values (part-source-modules written))]) (bytes-length content)) 100000.0)))

;; For the package that people install: compiles these parts, which are folders in `shipped`, and keeps them there, so that no start on the person's machine
;; has to. Nothing of them runs. Each is kept a second time as a part whose functions can be gone round (live.rkt), so that nobody waits when a part of theirs first does that (#1080).
(define (compile-shipped! shipped paths)
  (for ([path (in-list paths)])
    (define written (read-part-source path))
    (define libraries (part-libraries written (requests-of (part-source-manifest written))))
    (for ([live? '(#f #t)])
      (keep-part! (compiled-folder shipped) written libraries (compile-part written (part-space libraries) #:live? live?) #:live? live?))))
(define (compiled-folder shipped) (build-path shipped "compiled"))

;; What an owner may do goes by its id, so nobody else's part takes the name of a shipped one, or of one from another place that is loaded.
;; The person's copy of a shipped part is that part for all others, when the person allowed it to take its place.
(define (check-name-is-free manifest path from given)
  (define id (part-manifest-id manifest))
  (define standing-in (stand-in-request id))
  (define h (current-home))
  (define may? (and (member standing-in given) #t))
  (when (and h (not (eq? from 'shipped)) (not may?) (directory-exists? (build-path (home-shipped h) (symbol->string id))))
    (if (part-manifest-copy-of manifest)
        (raise-refused "~a is a copy of Rackmac's own part, and was not allowed to take its place" id)
        (raise-refused "~a is the name of a part of Rackmac's own: give yours another id in part.rktd" id)))
  (define (one-for-the-other? o)
    (if (eq? from 'shipped) (stands-in? o) (and may? (eq? (owner-from o) 'shipped))))
  (for ([o (in-list (loaded-owners))] #:when (and (eq? (owner-id o) id) (not (equal? (owner-source o) path)) (not (one-for-the-other? o))))
    (raise-refused "a part named ~a is loaded already, from ~a" id (owner-source o))))

;; A part that cannot be kept is only slower to load next time.
(define (keep-or-say! folder written libraries forms live?)
  (with-handlers ([exn:fail:filesystem? (lambda (e) (log-kernel-problem "a compiled part was not kept: ~a" (exn-message e)))])
    (keep-part! folder written libraries forms #:live? live?)))

;; Calls a procedure of the part's, as the part, under a deadline.
(define (call-part p proc #:deadline-ms [ms #f] . args)
  (define c (part-compartment p))
  (call-in-compartment c (lambda () (apply proc args))
                       #:deadline-ms (or ms (limits-callback-ms (owner-limits (part-owner p))))
                       #:subject (object-name proc)))
