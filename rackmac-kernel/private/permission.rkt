#lang racket/base
;; Restricted permissions (docs/TRUST.md §17): what reaches outside Rackmac, or can do anything, is asked about when a part's code first uses it. How often is the
;; person's to say, for all of them and for each. What acts only by being there, such as full access, is asked about when the part is loaded (question.rkt).
;;
;; A question never holds the window or a command. Work on a thread of the part's own waits for the answer. A command ends, what it changed is put back, and it
;; is run again when the person allowed it. Without a program that can ask (ask-with!), what was approved when the part was loaded stands.
(require racket/list racket/match
         "ambient.rkt" "errors.rkt" "grant.rkt" "home.rkt" "invoker.rkt" "kernel-file.rkt" "kernel-file-now.rkt" "live.rkt" "places.rkt" "register.rkt" "service.rkt")
(provide tell-of-load! permit! permit-part! permission-of permission-at-load asks-at-load? level-for allow-for-now! forget-for-now! spend! declare-reach! ask-with! near-with!
         (struct-out permission-question) take-question-of! ask-again-after! call-starting asked-now?)

;; ---- which there are --------------------------------------------------------------------------------

;; What of the window's program reaches outside without asking the person itself, so that whoever has it done does too: (kind . name) -> permission.
(define reaches (box (hash)))
(define (declare-reach! kind name permission)
  (only-kernel 'declare-reach!)
  (swap! reaches (lambda (h) (hash-set h (cons kind name) permission))))

;; The permission that a request falls under, or #f when it asks nothing.
(define (permission-of q) (or (permission-of-door q) (permission-at-load q)))
;; Of one that no door is asked for. To go round what reaches outside is to say what it does there; and to go round a function of a part is to do so with whatever
;; that part may do.
(define (permission-at-load q)
  (match q
    ['(full) 'full]
    [(list 'wrap (list 'function (app function-key-parts (list part _ _)))) (permission-through part)]
    [(list (or 'call 'wrap) (list kind name)) (hash-ref (unbox reaches) (cons kind name) #f)]
    [_ #f]))
(define (permission-through part)
  (for*/or ([o (in-list (loaded-owners))] #:when (and (held? o) (eq? (owner-id o) part)) [q (in-list (sort (filter known-request? (hash-keys (owner-grants o))) string<? #:key (lambda (q) (format "~s" q))))])
    (and (not (match q [(list 'wrap (list 'function _)) #t] [_ #f])) (permission-of q))))

;; What a part of the person's own has beside what it asks for. Taking a name, standing in for a service and going round a function are written in its manifest, since
;; the loader acts on them.
(implied-by-ownership!
 (lambda (q)
   (match q
     [(list (or 'documents 'notes) _) #t]
     [(list 'wrap (list 'function _)) #f]
     [(list (or 'call 'wrap) _) (not (permission-at-load q))]
     [_ #f])))

;; ---- how often ---------------------------------------------------------------------------------------

(define (level-for permission own? [f (home-kernel-file)])
  (define its (or (kernel-file-level f permission) (kernel-file-level f 'all)))
  (if own? its (stricter its (kernel-file-level f 'others))))
(define (stricter a b) (findf (lambda (l) (or (eq? l a) (eq? l b))) levels))

;; ---- what was answered -------------------------------------------------------------------------------

;; (list part request occasion) -> 'no, or (list 'yes program). occasion: the number of a command's run; #f for work that no command began; or 'next, for the run or the
;; start that follows the answer. Gone when Rackmac ends.
(define answers (box (hash)))
(define (swap! b f) (let retry () (define old (unbox b)) (unless (box-cas! b old (f old)) (retry))))
(define kept-runs 100)
(define (answer-for-now! part request occasion v)
  (swap! answers (lambda (h)
                   (define left (if (exact-integer? occasion) (for/hash ([(k x) (in-hash h)] #:unless (and (exact-integer? (third k)) (< (third k) (- occasion kept-runs)))) (values k x)) h))
                   (hash-set left (list part request occasion) v))))
(define (allow-for-now! part request #:program [program #f]) (answer-for-now! part request 'next (list 'yes program)))
;; Before the part is loaded, but for what was just allowed for that.
(define (forget-for-now! part)
  (swap! answers (lambda (h) (for/hash ([(k x) (in-hash h)] #:unless (and (eq? (first k) part) (not (eq? (third k) 'next)))) (values k x))))
  (swap! told (lambda (h) (for/hash ([(k x) (in-hash h)] #:unless (eq? (car k) part)) (values k x)))))
;; What was allowed for a start has done its work.
(define (spend! part)
  (swap! answers (lambda (h) (for/hash ([(k x) (in-hash h)] #:unless (and (eq? (first k) part) (eq? (third k) 'next))) (values k x)))))
(define (answered part request)
  (define occasion (current-run-id))
  (define h (unbox answers))
  (define now (hash-ref h (list part request occasion) #f))
  (define next (hash-ref h (list part request 'next) #f))
  (cond [now now]
        [next (swap! answers (lambda (h) (hash-remove h (list part request 'next))))
              (answer-for-now! part request occasion next)
              next]
        [else #f]))
(define told (box (hash)))
(define (allowed-for-good f part request) (findf (lambda (a) (equal? (allowed-request a) request)) (kernel-file-allowed f part)))

;; Whether the person has to be asked before a part that has the request can be loaded.
(define (asks-at-load? part request own? [f (home-kernel-file)])
  (define permission (permission-at-load request))
  (and permission
       (case (level-for permission own? f)
         [(once) (not (or (allowed-for-good f part request) (hash-ref (unbox answers) (list part request 'next) #f)))]
         [(each) (not (hash-ref (unbox answers) (list part request 'next) #f))]
         [else #f])))

;; Says what a part that was loaded may do by being there, where the person wants to be told and not asked.
(define (tell-of-load! part requests own?)
  (for ([q (in-list requests)])
    (define permission (permission-at-load q))
    (when (and permission (eq? 'tell (level-for permission own?))) (tell-once part q))))

;; ---- asking ------------------------------------------------------------------------------------------

;; For the window. part: its id. own?: whether it is the person's own. how: 'command, 'start or 'act, for one thing that the person had it do, which are done when
;; the person allows it; or 'work. level: 'each or 'once.
(struct permission-question (part own? request permission how level) #:transparent)
;; Given the question, and a procedure that takes the answer once: #f, #t, or the path of the program, as a string, when that was asked for by name.
(define asker (box #f))
(define (ask-with! f) (only-kernel 'ask-with!) (set-box! asker f))
;; Gives the folders of notes, and the files that are open.
(define near (box (lambda () '())))
(define (near-with! f) (only-kernel 'near-with!) (set-box! near f))
(define (near? path)
  (with-handlers ([exn:fail? (lambda (_) #f)])
    (call-in-kernel (lambda () (for/or ([p (in-list ((unbox near)))]) (below? path p))))))

;; Questions that the person has before them: (part . request) -> what to call with the answer.
(define open-questions (box (hash)))
(define (asked-now? part) (for/or ([k (in-hash-keys (unbox open-questions))]) (eq? (car k) part)))

(define (ask! q on-answer)
  (define key (cons (permission-question-part q) (permission-question-request q)))
  (define mine (box-immutable on-answer))       ; one of its own, also when the same is asked twice
  (swap! open-questions (lambda (h) (hash-update h key (lambda (all) (append all (list mine))) '())))
  (define first? (eq? mine (first (hash-ref (unbox open-questions) key (lambda () (list #f))))))
  (define once (make-semaphore 1))
  (define (answer! v)
    (when (semaphore-try-wait? once)
      (define waiting (hash-ref (unbox open-questions) key '()))
      (when (and v (eq? (permission-question-level q) 'once))
        (change-file! (lambda (f) (kernel-file-allow f (allowed (car key) (cdr key) (and (string? v) v))))))
      (swap! open-questions (lambda (h) (hash-remove h key)))
      (for ([tell (in-list waiting)]) ((unbox tell) v))))
  (when first?
    (call-in-kernel
     (lambda ()
       (thread (lambda () (with-handlers ([exn:fail? (lambda (e) (answer! #f) (raise e))]) ((unbox asker) q answer!)))))))
  (void))

;; What to ask when the run has ended, as the first thing that it was refused for: run -> question.
(define after-runs (box (hasheqv)))
;; The first question of the runs from this one on, or #f. None is asked twice.
(define (take-question-of! first-run)
  (define its (for/first ([k (in-list (sort (hash-keys (unbox after-runs)) <))] #:when (>= k first-run)) (hash-ref (unbox after-runs) k #f)))
  (swap! after-runs (lambda (h) (for/hasheqv ([(k q) (in-hash h)] #:when (< k first-run)) (values k q))))
  its)
;; again: does it once more when the person allows it.
(define (ask-again-after! q again)
  (ask! q (lambda (v)
            (when v
              (allow-for-now! (permission-question-part q) (permission-question-request q) #:program (and (string? v) v))
              (again)))))

;; Parts that are being loaded: id -> what loads it again.
(define starting (box (hasheq)))
(define (call-starting part again thunk)
  (dynamic-wind (lambda () (swap! starting (lambda (h) (hash-set h part again))))
                thunk
                (lambda () (swap! starting (lambda (h) (hash-remove h part))))))

;; Before a door does what the grant is for. Gives the path of the program that the person chose, when that is what was asked, or #f; and raises when it is not allowed.
(define (permit! g)
  (define request (grant-asks g))
  (and request (unbox asker) (current-home)
       (let ([permission (permission-of-door request)] [part (grant-holder g)])
         (unless-near g request (lambda () (allow-or-ask part request permission (grant-own? g)))))))
(define (unless-near g request ask)
  (if (and (memq (car request) '(file folder)) (near? (written-path (cadr (grant-request g))))) #f (ask)))
(define (grant-own? g) (for/or ([o (in-list (loaded-owners))]) (and (eq? (owner-id o) (grant-holder g)) (its-own? o))))

;; For what the window's program does for a part on its word, such as opening a link: does it, at once or when the person has allowed it. It raises nothing for that, since
;; to be asked is no failure of the part's callback.
(define (permit-part! o request do-it)
  (only-kernel 'permit-part!)
  (define asks? (and (held? o) (not (eq? (owner-from o) 'shipped)) (unbox asker) (current-home)))
  (when (or (not asks?)
            (with-handlers ([exn:fail:kernel:refused:asking? (lambda (_) #f)])
              (allow-or-ask (owner-id o) request (permission-of request) (its-own? o) do-it)
              #t))
    (void (do-it))))

(define (allow-or-ask part request permission own? [do-it #f])
  (define f (home-kernel-file))
  (define level (level-for permission own? f))
  (define kept (and (eq? level 'once) (allowed-for-good f part request)))
  (define now (and (not do-it) (answered part request)))
  (define by-name? (request-by-name? request))
  (define (refuse make)
    (raise (make (format "~a was not allowed to do this: ~a" part (request-short request)) (current-continuation-marks))))
  (match now
    [(list 'yes program) program]
    ['no (refuse exn:fail:kernel:refused)]
    [_
     (define found (and by-name? (found-program (cadr request))))
     (cond
       [kept (allowed-program kept)]
       [(and (memq level '(tell never)) (or found (not by-name?)))
        (when (eq? level 'tell) (tell-once part request))
        found]
       [else
        (define again (hash-ref (unbox starting) part #f))
        (define run (current-run-id))
        (define how (cond [do-it 'act] [(not (visit-now)) 'work] [again 'start] [run 'command] [else 'work]))
        (define q (permission-question part own? request permission how (if (eq? level 'each) 'each 'once)))
        (cond
          [(and (not do-it) (not (visit-now)))
           (define reply (make-channel))
           (define me (current-thread))
           (ask! q (lambda (v)
                     (answer-for-now! part request run (if v (list 'yes (and (string? v) v)) 'no))
                     (call-in-kernel (lambda () (thread (lambda () (sync (channel-put-evt reply (list v)) (thread-dead-evt me))))))))
           (match (sync reply (handle-evt (run-stopped-evt) (lambda (_) '(#f))))
             [(list #f) (refuse exn:fail:kernel:refused)]
             [(list v) (and (string? v) v)])]
          [else
           (if do-it
               (ask! q (lambda (v) (when v (do-it))))
               (case how
             [(start) (ask-again-after! q again)]
             [(command) (swap! after-runs (lambda (h) (if (hash-has-key? h run) h (hash-set h run q))))]
             [else (ask-again-after! q void)]))
           (raise (exn:fail:kernel:refused:asking (format "~a needs your permission first: ~a" part (request-short request)) (current-continuation-marks)))])])]))
(define (tell-once part request)
  (define key (cons part request))
  (unless (hash-has-key? (unbox told) key)
    (swap! told (lambda (h) (hash-set h key #t)))
    (report! (report 'info kernel-owner part (request-short request) 'permission))))

;; What it did, in a few words.
(define (request-short q)
  (match q
    [(list (or 'file 'folder) path 'read) (format "read ~a" path)]
    [(list (or 'file 'folder) path _) (format "change ~a" path)]
    [(list 'network host _) (format "connect to ~a" host)]
    [(list 'program name) (format "run the program ~a" name)]
    [(list 'environment name) (format "read the environment variable ~a" name)]
    ['(clipboard-read) "read the clipboard"]
    ['(full) "do all that you can on this computer"]
    ['(open-with-system) "open something in another program"]
    [_ (format "~s" q)]))
