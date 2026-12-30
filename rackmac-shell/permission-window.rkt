#lang racket/base
;; Asking the person before a part uses what is restricted (docs/TRUST.md §17): files elsewhere, the network, other programs, what may be secret. The question says
;; which part, what it wants to do and what can go wrong. It is in a window of its own, where nothing of a part's can lie over it or look like it. For what the
;; person has just begun the window comes to the front; for work that goes on by itself a bar in the main window says that there is a question, and takes no keyboard.
(require racket/contract/base racket/list racket/match racket/path
         (only-in "../rally/rally/main.rkt" action ask-choice button call-soon choose-file column computed element? open-window row scroll-area signal signal-map signal-observe! signal-peek signal-ref signal-set! signal-view
                  text window-closed? window-to-front! window?)
         (only-in "../rally/rally-kit/info-bar.rkt" info-bar)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/window.rkt" ask-with! near-with! declare-reach! permission-question-part permission-question-own? permission-question-request
                                               permission-question-permission permission-question-how permission-question-level)
         (only-in "folders.rkt" all-notes-folders) "look.rkt" "refusal.rkt" "stop.rkt" "workspace.rkt")
(provide
 (contract-out
  [permission-window (-> (or/c #f window?))]                          ; while it is open
  [ask-over! (-> (-> (or/c #f window?)) void?)]                       ; gives the main window: window.rkt says it
  ;; on-gone: called when a button of it had the keyboard, and it goes.
  [permission-bar (-> (-> window?) (-> any) element?)]
  [found-program (-> string? (or/c #f string?))]                      ; the program of that name on this computer
  [as-written (-> path? string?)]))

;; q: the kernel's question. answer!: takes #f, #t or the program's path.
(struct asked (q answer!))
(define waiting (signal '()))      ; the oldest first; only the interface thread changes it
(define window #f)
(define main-window (lambda () #f))
(define (ask-over! which) (set! main-window which))
(define (permission-window) (and window (not (window-closed? window)) window))
(define (for-now? a) (not (eq? 'work (permission-question-how (asked-q a)))))

(ask-with!
 (lambda (q answer!)
   (call-soon (lambda ()
                (define a (asked q answer!))
                (signal-set! waiting (append (signal-peek waiting) (list a)))
                (cond [(permission-window) (when (for-now? a) (window-to-front! window))]
                      [(for-now? a) (show!)])))))
(near-with!
 (lambda ()
   (append (all-notes-folders)
           (for*/list ([r (in-hash-values (workspace-documents (current-workspace)))] [source (in-value (document-record-source r))] #:when (path? source)) source))))

;; What does on a part's word what the person is asked about when a part does it itself.
(for ([its '((command open-link network) (command open-listed-file programs) (command show-in-folder programs)
                ;; they put what was copied in any program into the document, where the part can read it (#1063)
                (command paste-as-markdown secrets) (command paste-formatted secrets) (command paste-with-formatting secrets) (service assistant network))])
  (declare-reach! (first its) (second its) (third its)))

(define (answered! a answer)
  (when (memq a (signal-peek waiting))
    (signal-set! waiting (remq a (signal-peek waiting)))
    (when (and (null? (signal-peek waiting)) (permission-window)) (close-over! window (main-window)))
    (with-handlers ([exn:fail? (lambda (e) (ask-choice #f (format "\u201c~a\u201d could not go on." (permission-question-part (asked-q a))) '("OK") void #:detail (exn-message e) #:default 0))])
      (void ((asked-answer! a) answer)))))

(define (show!)
  (cond
    [(permission-window) (window-to-front! window)]
    [(pair? (signal-peek waiting))
     (set! window
           (open-window (hear-stop! (signal-view #:grow 1 (signal-map (lambda (all) (and (pair? all) (first all))) waiting) (lambda (a) (if a (page a) (column)))))
                        #:title "Allow This?" #:width 460 #:height 340 #:min-width 380 #:min-height 240 #:menu-bar? #f #:follow-appearance window-theme
                        ;; Over the main window, and in the middle of it.
                        #:owner (let ([w (main-window)]) (and w (not (window-closed? w)) w))
                        ;; Closing it allows nothing.
                        #:on-close (lambda ()
                                     (keyboard-back! (main-window))
                                     (for ([a (in-list (signal-peek waiting))]) (answered! a #f)))))
     (window-to-front! window)]))

;; ---- the question -------------------------------------------------------------------------------------

(define (risk permission request)
  (case permission
    [(files)
     (string-append "This file or folder is outside your notes and the documents you have open. "
                    (match request
                      [(list (or 'file 'folder) _ 'read) "The part sees all that is in it, but cannot change it."]
                      [_ "A fault in the part can damage what is there."]))]
    [(network) "What the part can see, such as the document you use it in, can be sent there."]
    [(programs) "Another program can do all that you can on this computer, and Rackmac does not hold it to anything."]
    [(secrets) "This can hold passwords, keys and other private things."]
    [else "Rackmac cannot hold the part to anything then."]))

(define (page a)
  (define q (asked-q a))
  (define part (permission-question-part q))
  (define request (permission-question-request q))
  (define by-name? (request-by-name? request))
  (define program (signal (and by-name? (or (program-from-before part request) (found-program (second request))))))
  (define (choose!)
    (define now (signal-peek program))
    (choose-file window 'open #:title (format "Which Program Is ~a?" (second request)) #:directory (and now (path-only now))
                 (lambda (paths) (when (pair? paths) (signal-set! program (as-written (first paths)))))))
  (define (allow!)
    (cond [(not by-name?) (answered! a #t)]
          [(signal-peek program) => (lambda (its) (answered! a its))]
          [else (choose!)]))
  (define wants
    (if by-name?
        (signal-map (lambda (its) (if its (request-words (list 'program (second request) its)) (string-append (request-words request) ". It was not found on this computer: choose it"))) program)
        (request-words request)))
  (define (refuse!) (answered! a #f))
  (define (small words) (text words #:font 'caption #:foreground 'text-2 #:wrap? #t))
  (define heading
    (text (format (if (permission-question-own? q) "Your part \u201c~a\u201d wants to do this:" "The part \u201c~a\u201d, which is not your own, wants to do this:") part)
          #:style-class 'heading #:wrap? #t))
  (define its-words (text wants #:wrap? #t #:grow 1))
  (define what-can-happen (text (risk (permission-question-permission q) request) #:wrap? #t))
  (define then
    (small (case (permission-question-how q)
             [(command) "The command has stopped, and what it had changed is put back. It runs again when you allow this."]
             [(start) "The part is not on yet. It is turned on when you allow this."]
             [(act) "It is done when you allow this."]
             [else "Only this part of its work waits for your answer."])))
  (define how-often
    (small (string-append (if (eq? 'each (permission-question-level q)) "You are asked this each time. " "You are asked this once for this part. ")
                          "Tools > Parts has what you allowed, and how often you are asked.")))
  (define refusing (button "Don\u2019t Allow" #:action refuse!))
  (refuses-first
   (column #:grow 1 #:padding 20 #:gap 12 #:align 'stretch
           heading
           (scroll-area #:grow 1
                        (column #:gap 12 #:align 'stretch
                                (row #:gap 8 #:align 'start
                                     its-words
                                     (and by-name? (button "Choose\u2026" #:name (format "Choose the program ~a" (second request)) #:action choose!)))
                                what-can-happen then how-often))
           (row #:gap 8 (column #:grow 1) refusing (button "Allow" #:action allow!)))
   refusing (list heading its-words what-can-happen then how-often) refuse!))

;; ---- the bar -----------------------------------------------------------------------------------------

(define (permission-bar _window on-gone)
  (define first-one (signal-map (lambda (all) (findf (lambda (a) (not (for-now? a))) all)) waiting))
  (row #:gap 8 #:align 'center #:visible? (signal-map (lambda (a) (and a #t)) first-one)
       (info-bar (signal-map (lambda (a) (if a (format "The part \u201c~a\u201d is waiting for your permission." (permission-question-part (asked-q a))) "")) first-one)
                 #:kind 'caution #:grow 1 #:on-dismiss (lambda () (let ([a (signal-peek first-one)]) (when a (answered! a #f))) (on-gone)))
       (button "Answer\u2026" #:action show!)))

;; ---- programs ----------------------------------------------------------------------------------------

;; An application on a Mac is not told of the places where Homebrew and others put theirs.
(define (found-program name)
  (define ending (if (eq? (system-type) 'windows) ".exe" ""))
  (define p (for/or ([place (in-list (list* name (if (eq? (system-type) 'windows) '() (for/list ([folder '("/opt/homebrew/bin" "/usr/local/bin")]) (build-path folder name)))))])
              (find-executable-path (if (path? place) place (string-append place ending)))))
  (and p (as-written p)))
(define (as-written p) (path->string (simplify-path (path->complete-path p) #f)))
