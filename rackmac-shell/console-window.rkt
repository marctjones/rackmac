#lang racket/base
;; The Racket Console (rackmac #684): a window to try Racket, the part language, or something inside a part of one's own. Typing it is the approval
;; (docs/TRUST.md §8). Racket runs apart from Rackmac without reach to files or the network; what is typed into a part has that part's grants.
(require racket/contract/base racket/list
         (only-in "../rally/rally/main.rkt" button call-soon choice column computed focus! open-window row signal signal-map signal-peek signal-ref signal-set! signal-view text while-attached!
                  window-closed? window-to-front! window?)
         (only-in "../rally/rally/editor.rkt" text-style)
         (only-in "../rally/rally-kit/console.rkt" console make-transcript transcript-add! transcript-clear! transcript-output)
         "../rackmac-kernel/main.rkt" (only-in "console-session.rkt" language-session part-session racket-session session-end! session-enter! session-stop!)
         "error-place.rkt" (only-in "folders.rkt" all-notes-folders) "look.rkt" "menus.rkt" "parts.rkt" "registry-changes.rkt" "stop.rkt" "window.rkt" (only-in "../rackmac-elements/owners.rkt" while-attached!))
(provide open-racket-console (contract-out [console-window (-> (or/c #f window?))]))

(define shown #f)
(define (console-window) (and shown (not (window-closed? shown)) shown))
(define stop-shown void)
(also-stops! (lambda () (stop-shown)) #:by-escape? #f)

(define-command (open-racket-console)
  #:title "Racket &Console\u2026" #:repeatable? #f
  #:help "Opens a window in which you type Racket and see at once what it gives: by itself, in the language of parts, or inside one of your own parts."
  (call-soon (lambda () (if (console-window) (window-to-front! shown) (open!)))))
(void (register! 'menu-item 'open-racket-console (menu-item 'open-racket-console 'tools 20 30)))

;; Where what is typed runs: 'racket, 'language, or the id of a part of the person's that is on.
(define (places)
  (list* 'racket
         (if (safe-mode?) '() (cons 'language (for/list ([p (in-list (own-parts))] #:when (memq (own-part-state p) '(on changed))) (own-part-id p))))))
(define (place-title p) (case p [(racket) "Racket"] [(language) "The part language"] [else (format "Your part \u201C~a\u201D" p)]))
(define (place-help p)
  (case p
    [(racket) "Apart from Rackmac. It cannot reach your files, the network or other programs."]
    [(language) "In a part of its own inside Rackmac, which was given nothing. What it adds, such as a command, stays until you close this window or choose another place."]
    [else "Inside the part, with its own names and with all that you allowed it. Loading the part again forgets what you defined here."]))

;; Whether each expression in s has its end. One that cannot be read counts as ended, so that the person is told what is wrong with it.
(define (whole? s)
  (with-handlers ([exn:fail:read:eof? (lambda (_) #f)] [exn:fail:read? (lambda (_) #t)])
    (for ([_ (in-port read (open-input-string s))]) (void))
    #t))

(define (open!)
  (define place (signal 'racket))
  (define busy? (signal #t))         ; until the place waits to be told something
  (define wrong-at (signal #f))      ; the file of a part and the line, for the last thing that was typed
  (define now #f)                    ; the session
  (define note-style (text-style #:color 'text-2 #:slant 'italic))
  (define talk
    (make-transcript #:on-enter (lambda (s) (signal-set! wrong-at #f) ((session-enter! now) s))
                     ;; a program that runs in the Racket apart reads lines, whatever is in them
                     #:complete? (lambda (s) (or (and (signal-peek busy?) (eq? (signal-peek place) 'racket)) (whole? s)))))
  (define (note! words) (transcript-add! talk (string-append words "\n") #:style note-style))
  (define (begin!)
    (signal-set! busy? #t)
    (signal-set! wrong-at #f)
    (define mine (box #f))           ; what the session before still says is not heard
    (set! current mine)
    (define (hear! m)
      (case (car m)
        [(printed) (when (eq? current mine) (write-bytes (cadr m) (transcript-output talk)))]
        [else
         (call-soon (lambda ()
                      (when (eq? current mine)
                        (case (car m)
                          [(busy) (signal-set! busy? (cadr m))]
                          [(wrong) (signal-set! wrong-at (cons (cadr m) (caddr m)))]
                          [(gone) (note! (string-append (cadr m) " Choose Start Again to go on.")) (signal-set! busy? #t)]))))]))
    (define p (signal-peek place))
    (set! now (case p
                [(racket) (racket-session #:private (all-notes-folders) hear!)]
                [(language) (language-session hear!)]
                [else (part-session p hear!)])))
  (define current #f)
  (define (start-again!)
    ((session-end! now))
    (note! (if (memq (signal-peek place) '(racket language)) "Started again. What was defined is gone." "Started again."))
    (begin!))
  ;; In a part what was defined stays; the Racket apart can only be ended.
  (define (stop!)
    (when (signal-peek busy?)
      (cond [(eq? (signal-peek place) 'racket) (start-again!)]
            [else ((session-stop! now)) (note! "Stopped.")])))
  (define (go-to! p)
    (unless (eq? p (signal-peek place))
      ((session-end! now))
      (signal-set! place p)
      (note! (format "~a:" (place-title p)))
      (begin!)))
  (begin!)
  (define changes (registry-signal))
  (define options (computed (lambda () (signal-ref changes) (remove-duplicates (append (places) (list (signal-ref place))))) #:equal? equal?))
  (define typed-in (console talk #:grow 1))
  (define page
    (column #:align 'stretch
            (column #:padding 12 #:gap 6 #:align 'stretch
                    (row #:gap 8 #:align 'center
                         (text "Runs in:")
                         (signal-view options
                                      (lambda (its)
                                        (choice (map place-title its) #:name "Where it runs" #:selection (signal-map (lambda (p) (index-of its p)) place)
                                                #:on-change (lambda (i) (when i (go-to! (list-ref its i))))))))
                    (text (signal-map place-help place) #:font 'caption #:foreground 'text-2 #:wrap? #t))
            typed-in
            (row #:padding 12 #:gap 8 #:align 'center
                 (text (signal-map (lambda (b) (if b "Running\u2026" "Ready.")) busy?) #:live 'polite #:grow 1)
                 (button (computed (lambda () (let ([at (signal-ref wrong-at)]) (if at (place-button at) "")))) #:visible? (signal-map (lambda (at) (and at #t)) wrong-at)
                         #:action (lambda () (let ([at (signal-peek wrong-at)]) (when at (show-error-place! at)))))
                 (button "Clear" #:action (lambda () (transcript-clear! talk)))
                 (button "Start Again" #:action start-again!)
                 (button "Stop" #:enabled? busy? #:action stop!))))
  (while-attached! page (lambda () (lambda () (set! current #f) (set! stop-shown void) ((session-end! now)))))
  (set! stop-shown stop!)
  (set! shown (open-window (hear-stop! page) #:title "Racket Console" #:width 680 #:height 480 #:min-width 420 #:min-height 260
                           #:menu-bar? #f #:follow-appearance window-theme #:owner (open-shell!)))
  (focus! typed-in shown))
