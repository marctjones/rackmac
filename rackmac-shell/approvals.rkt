#lang racket/base
;; Asking the person about parts of theirs that are not approved (docs/REDESIGN.md §3.4), one after another. In a window of its own,
;; where nothing of a part's can lie over it or look like it. Nothing of a part has run before the answer.
(require racket/contract/base racket/list
         (only-in "../rally/main.rkt" button column open-window row scroll-area signal signal-peek signal-set! signal-view text window-close! window-to-front! window?)
         "../rackmac-kernel/main.rkt" "look.rkt")
(provide (contract-out [ask-about-parts! (-> (listof question?) #:owner window? void?)]))

(define (ask-about-parts! questions #:owner owner)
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
          (load-part! (question-path q) #:from 'person #:approval (answer-question! q (question-requests q)))
          #f))
      (if failed (signal-set! problem failed) (next!)))
    (define window
      (open-window (signal-view #:grow 1 left (lambda (qs) (page (first qs) problem allow! next!)))
                   #:title "Allow a Part?" #:width 480 #:height 420 #:min-width 380 #:min-height 260 #:menu-bar? #f
                   #:follow-appearance window-theme #:owner owner))
    (window-to-front! window)))

(define (page q problem allow! next!)
  (define requests (question-requests q))
  (define before (question-before q))
  (column #:grow 1 #:padding 20 #:gap 12 #:align 'stretch
          (text (format "Turn on the part \u201c~a\u201d?" (question-part q)) #:style-class 'heading)
          (text (path->string (question-path q)) #:font 'caption #:foreground 'text-2 #:wrap? #t)
          (text (cond [(null? requests) "It asks for nothing beyond showing a panel of its own and adding commands."]
                      [(null? before) "It asks to:"]
                      [else "It has changed since you allowed it. It asks to:"])
                #:wrap? #t)
          (scroll-area #:grow 1
                       (apply column #:gap 8 #:align 'stretch
                              (for/list ([r (in-list requests)])
                                (text (string-append "\u2022 " (if (or (null? before) (member r before)) "" "New: ") (request-words r)) #:wrap? #t))))
          (signal-view problem (lambda (p) (text (if p (string-append "It could not be turned on. " p) "") #:wrap? #t)))
          (row #:gap 8 (column #:grow 1)
               (button "Not Now" #:action next!)
               (button "Allow and Turn On" #:action (lambda () (allow! q))))))
