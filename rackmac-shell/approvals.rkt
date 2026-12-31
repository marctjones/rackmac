#lang racket/base
;; Asking the person about parts of theirs that are not approved (docs/REDESIGN.md §3.4), one after another, and turning on one of theirs. The
;; questions are in a window of their own, where nothing of a part's can lie over it or look like it. Nothing of a part has run before the answer.
(require racket/contract/base racket/list racket/path racket/string
         (only-in "../rally/rally/main.rkt" ask-choice button checkbox choose-file column computed open-window row scroll-area signal signal-map signal-peek signal-ref signal-set! signal-view text window-close!
                  window-closed? window-to-front! window?)
         "../rackmac-kernel/main.rkt" "error-place.rkt" "look.rkt" "parts.rkt" "permission-window.rkt" "refusal.rkt" "stop.rkt")
(provide
 (contract-out
  ;; on-allowed: called with the id of each that was allowed and is on
  [ask-about-parts! (->* ((listof question?) #:owner window?) (#:on-allowed (-> symbol? any)) void?)]
  [asking-window (-> (or/c #f window?))]    ; the window with the questions, while it is open
  ;; Loads the part in the folder as its files are now, in place of the one that is loaded, and asks first when these were not approved. When
  ;; it cannot be loaded the person is told and the one from before goes on.
  [load-with-approval! (->* (path-string? #:owner window?) (#:on-allowed (-> symbol? any)) void?)]))

(define asking #f)    ; the window with the questions, one at a time
(define (asking-window) (and asking (not (window-closed? asking)) asking))

(define (load! path approval)
  (turn-on-part! (approval-part approval))
  (void (call-with-copies-from-before (lambda () (load-part-again! path #:from 'person #:approval approval)))))

(define (load-with-approval! path #:owner owner #:on-allowed [on-allowed void])
  (define (tell e)
    (define place (error-place path e))
    (ask-choice owner "The part could not be turned on." (if place (list "OK" (place-button place)) '("OK"))
                (lambda (answer) (when (eqv? answer 1) (show-error-place! place)))
                #:detail (exn-message e) #:default 0))
  (with-handlers ([exn:fail:kernel:refused:asking? void]      ; the question about it is there (permission-window.rkt)
                  [exn:fail? tell])
    (when (safe-mode?) (raise-user-error "In safe mode only Rackmac's own parts are on. Restart Rackmac to use yours."))
    (define q (part-question path))
    (cond
      [q (ask-about-parts! (list q) #:owner owner #:on-allowed on-allowed)]
      [else (define approval (approval-for path))
            (load! path approval)
            (void (on-allowed (approval-part approval)))])))

(define (ask-about-parts! questions #:owner owner #:on-allowed [on-allowed void])
  (when (asking-window) (window-close! asking))   ; what it asked about may have changed since
  (unless (null? questions)
    (define left (signal questions #:equal? eq?))
    (define problem (signal #f))      ; what was raised when it was turned on
    (define (next!)
      (define more (rest (signal-peek left)))
      (signal-set! problem #f)
      (if (null? more) (window-close! window) (signal-set! left more)))
    ;; Approved for what the person left ticked, and loaded with that. When it cannot do without the rest, that was no answer: it is asked again.
    (define (allow! q allowed mine? inside?)
      (define failed
        (with-handlers ([exn:fail:kernel:refused:asking? (lambda (_) #f)] [exn:fail? values])
          (define approval (answer-question! q allowed #:mine? mine? #:inside? inside?))
          (with-handlers ([exn:fail? (lambda (e)
                                       (unless (or (exn:fail:kernel:refused:asking? e) (= (length allowed) (length (question-requests q))))
                                         (unless (eq? (question-whose q) 'own) (disown-part! (question-part q)))
                                         (withdraw-approval! approval))
                                       (raise e))])
            (load! (question-path q) approval))
          #f))
      (cond [failed (signal-set! problem failed)]
            [else (next!)
                  (unless (asked-now? (question-part q)) (void (on-allowed (question-part q))))]))
    (define known (map approval-part (approvals-now)))
    (define window
      (open-window (hear-stop! (signal-view #:grow 1 left (lambda (qs) (page (first qs) (and (memq (question-part (first qs)) known) #t) problem allow! next!))))
                   #:title "Allow a Part?" #:width 520 #:height 560 #:min-width 380 #:min-height 300 #:menu-bar? #f
                   #:follow-appearance window-theme #:owner owner))
    (set! asking window)
    (window-to-front! window)))

(define apart-words "It runs in a program of its own. The system keeps that from your files, other programs and the network, and Rackmac gives it only what you allow here.")
(define (no-apart-words why)
  (format "On this system it cannot be kept in a program of its own (~a), so it runs inside Rackmac. Somebody who means harm could get at your files from there. Turn it on only when you trust who made it." why))
(define inside-label "Run it inside Rackmac")
(define inside-risk "It can then get at all that you can when it means harm, so do this only when you trust who made it.")
(define only-inside " (only inside Rackmac)")
(define mine-words "This is my own part. Do not ask again when its files change, also when I change them in another program.")
;; known?: whether other contents of the part were allowed before.
(define (page q known? problem allow! next!)
  (define requests (question-requests q))
  (define before (question-before q))
  (define new (remove* before requests))
  ;; For a program that is asked for by name: the request -> its path, or #f until the person has pointed to one.
  (define programs
    (signal (for/hash ([r (in-list requests)] #:when (request-by-name? r))
              (define before (program-from-before (question-part q) r))
              (values r (if (and before (file-exists? before)) before (found-program (second r)))))))
  (define (lacking? r) (and (request-by-name? r) (not (hash-ref (signal-peek programs) r))))
  (define allowed (signal (filter (lambda (r) (not (lacking? r))) requests)))
  (define (allow-one! r on?) (signal-set! allowed (filter (lambda (o) (if (equal? o r) on? (member o (signal-peek allowed)))) requests)))
  (define (choose-program! r)
    (define now (hash-ref (signal-peek programs) r))
    (choose-file asking 'open #:title (format "Which Program Is ~a?" (second r)) #:directory (and now (path-only now))
                 (lambda (paths)
                   (when (pair? paths)
                     (signal-set! programs (hash-set (signal-peek programs) r (as-written (first paths))))
                     (allow-one! r #t)))))
  (define (approved r) (if (request-by-name? r) (list 'program (second r) (hash-ref (signal-peek programs) r)) r))
  (define mine? (signal (eq? (question-whose q) 'own)))
  (define own? (eq? (question-whose q) 'own))
  (define no-apart (and (not own?) (apart-problem)))
  (define inside? (signal #f))
  ;; What it was ticked for and cannot have where it would run.
  (define lacks (if (or own? no-apart) '() (lacks-apart requests)))
  (define in-vain (computed (lambda () (if (or (signal-ref mine?) (signal-ref inside?)) '() (filter (lambda (r) (member r (signal-ref allowed))) lacks)))))
  (define asks
    (cond [(eq? (question-whose q) 'own) "It asks to:"]
          [(null? requests) "This one asks for nothing more."]
          [(and known? (null? new)) "This one asks for nothing new. It can also:"]
          [else "This one also asks to:"]))
  (define heading (text (format "Turn on the part \u201c~a\u201d?" (question-part q)) #:style-class 'heading))
  (define said
    (text (string-append (cond [(eq? (question-whose q) 'own) "It is your own, and does something that you are asked about before it is on. "]
                               [(eq? (question-whose q) 'changed) "It is your own, and another program than Rackmac has changed its files. "]
                               [known? "It has changed since you allowed it. "]
                               [else "It was not made here. "])
                         (cond [own? ""]
                               [no-apart (string-append (no-apart-words no-apart) " ")]
                               [else (string-append apart-words " ")])
                         (if own? "" every-part) " " asks)
          #:wrap? #t))
  (define refusing (button "Not Now" #:action next!))
  (refuses-first
   (column #:grow 1 #:padding 20 #:gap 12 #:align 'stretch
          heading
          (text (path->string (question-path q)) #:font 'caption #:foreground 'text-2 #:wrap? #t)
          said
          (scroll-area #:grow 1
                       (apply column #:gap 8 #:align 'stretch
                              (append
                               (for/list ([r (in-list requests)])
                                 (define said-new (if (and known? (member r new)) "New: " ""))
                                 (define where (if (member r lacks) only-inside ""))
                                 (define words
                                   (if (request-by-name? r)
                                       (computed (lambda ()
                                                   (define path (hash-ref (signal-ref programs) r))
                                                   (string-append said-new (request-words (if path (list 'program (second r) path) r))
                                                                  (if path "" ". It was not found on this computer: choose it"))))
                                       (string-append said-new (request-words r) where)))
                                 ;; the words stand beside the box: in it they would be cut off at the end of the line
                                 (row #:gap 8 #:align 'start
                                      (checkbox "" #:name words #:checked? (signal-map (lambda (all) (and (member r all) #t)) allowed)
                                                #:on-change (lambda (on?) (if (and on? (lacking? r)) (choose-program! r) (allow-one! r on?))))
                                      (text words #:wrap? #t #:grow 1)
                                      (and (request-by-name? r) (button "Choose\u2026" #:name (format "Choose the program ~a" (second r)) #:action (lambda () (choose-program! r))))))
                               (list (and (pair? requests) (text "Take the tick off what you do not want to allow. The part may then not do all that it says." #:font 'caption #:foreground 'text-2 #:wrap? #t))
                                    (and (not (eq? (question-whose q) 'own))
                                         (row #:gap 8 #:align 'start
                                              (checkbox "" #:name mine-words #:checked? mine? #:on-change (lambda (on?) (signal-set! mine? on?)))
                                              (text mine-words #:wrap? #t #:grow 1)))))))
          ;; under the list, where it is in view however much the part asks for
          (and (not own?) (not no-apart)
               (column #:gap 2 #:align 'stretch
                       (checkbox inside-label #:name (string-append inside-label ". " inside-risk) #:checked? inside? #:on-change (lambda (on?) (signal-set! inside? on?)))
                       (text inside-risk #:font 'caption #:foreground 'text-2 #:wrap? #t)))
          (signal-view in-vain
                       (lambda (them)
                         (text (if (null? them)
                                   ""
                                   (format "It cannot do what is marked \u201c~a\u201d in a program of its own. Take the ticks off that, or let it run inside." (substring only-inside 2 (sub1 (string-length only-inside)))))
                               #:wrap? #t)))
          (signal-view problem
                       (lambda (e)
                         (define place (and e (error-place (question-path q) e)))
                         (row #:gap 8 #:align 'start
                              (text (if e (string-append "It could not be turned on. " (exn-message e)) "") #:wrap? #t #:grow 1)
                              (and place (button (place-button place) #:action (lambda () (show-error-place! place)))))))
          (row #:gap 8 (column #:grow 1)
               refusing
               (button "Allow and Turn On" #:action (lambda () (allow! q (map approved (signal-peek allowed)) (signal-peek mine?) (signal-peek inside?))))))
   refusing (list heading said) next!))
