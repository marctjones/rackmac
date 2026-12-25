#lang racket/base
;; Asking the person about parts of theirs that are not approved (docs/REDESIGN.md §3.4), one after another, and turning on one of theirs. The
;; questions are in a window of their own, where nothing of a part's can lie over it or look like it. Nothing of a part has run before the answer.
(require racket/contract/base racket/list
         (only-in "../rally/rally/main.rkt" ask-choice button column open-window row scroll-area signal signal-peek signal-set! signal-view text window-close!
                  window-closed? window-to-front! window?)
         "../rackmac-kernel/main.rkt" "look.rkt" "parts.rkt" "stop.rkt")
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
  (define (tell problem) (ask-choice owner "The part could not be turned on." '("OK") void #:detail problem #:default 0))
  (with-handlers ([exn:fail? (lambda (e) (tell (exn-message e)))])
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
    (define problem (signal #f))
    (define (next!)
      (define more (rest (signal-peek left)))
      (signal-set! problem #f)
      (if (null? more) (window-close! window) (signal-set! left more)))
    ;; Approved for all that it asks for, and loaded with that.
    (define (allow! q)
      (define failed
        (with-handlers ([exn:fail? exn-message])
          (load! (question-path q) (answer-question! q (question-requests q)))
          #f))
      (cond [failed (signal-set! problem failed)]
            [else (next!)
                  (void (on-allowed (question-part q)))]))
    (define known (map approval-part (approvals-now)))
    (define window
      (open-window (hear-stop! (signal-view #:grow 1 left (lambda (qs) (page (first qs) (and (memq (question-part (first qs)) known) #t) problem allow! next!))))
                   #:title "Allow a Part?" #:width 480 #:height 420 #:min-width 380 #:min-height 260 #:menu-bar? #f
                   #:follow-appearance window-theme #:owner owner))
    (set! asking window)
    (window-to-front! window)))

;; known?: whether other contents of the part were allowed before.
(define (page q known? problem allow! next!)
  (define requests (question-requests q))
  (define before (question-before q))
  (define new (remove* before requests))
  (define asks
    (cond [(null? requests) "This one asks for nothing more."]
          [(and known? (null? new)) "This one asks for nothing new. It can also:"]
          [else "This one also asks to:"]))
  (column #:grow 1 #:padding 20 #:gap 12 #:align 'stretch
          (text (format "Turn on the part \u201c~a\u201d?" (question-part q)) #:style-class 'heading)
          (text (path->string (question-path q)) #:font 'caption #:foreground 'text-2 #:wrap? #t)
          (text (string-append (if known? "It has changed since you allowed it. " "") every-part " " asks) #:wrap? #t)
          (scroll-area #:grow 1
                       (apply column #:gap 8 #:align 'stretch
                              (for/list ([r (in-list requests)])
                                (text (string-append "\u2022 " (if (and known? (memf (lambda (n) (equal? n r)) new)) "New: " "") (request-words r)) #:wrap? #t))))
          (signal-view problem (lambda (p) (text (if p (string-append "It could not be turned on. " p) "") #:wrap? #t)))
          (row #:gap 8 (column #:grow 1)
               (button "Not Now" #:action next!)
               (button "Allow and Turn On" #:action (lambda () (allow! q))))))
