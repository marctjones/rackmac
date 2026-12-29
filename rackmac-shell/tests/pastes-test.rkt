#lang racket/base
;; What a part's controls do with the clipboard (#1063): the person's own Paste goes into them, and what the part itself sets off does not, unless it has the grant
;; (clipboard-read). And whose code runs, as Rally is told of it (rackmac-elements/owners.rkt).
(require "isolated.rkt" rackunit racket/list racket/match
         (only-in "../../rally/rally/main.rkt" open-window set-clipboard-text! signal signal-view stack text-field)
         (only-in "../../rally/rally/owners.rkt" owned-view?)
         (only-in "../../rally/rally/editor.rkt" editor-state-string text-view-document)
         (only-in "../../rally/rally/element.rkt" [current-owner rallys-owner] element-owner)
         (only-in "../../rally/rally/test.rkt" click! find handle-element press! window-run-frame!)
         "../../rackmac-kernel/main.rkt" (only-in "../../rackmac-kernel/window.rkt" kernels-own)
         "support.rkt" "../views.rkt")
(start-shell!)

;; Its body gives a list of procedures, which run as the part. `own` holds the text view that it made last.
(define (part id #:needs [needs '()] . body)
  (load-approved! (apply part-folder id `((needs (view elements) ,@needs)) '(require rackmac/elements rackmac/editor) '(provide start)
                         '(define own (box #f))
                         '(define (made #:keymap [keys #f] #:styled? [styled? #f])
                            (set-box! own (text-view #:document (text-document "") #:keymap keys #:styled? styled?))
                            (unbox own))
                         '(define (words) (editor-state-string (text-view-document (unbox own))))
                         (append (drop-right body 1) `((define (start grants) (list words ,@(last body))))))))
(define (shown el) (begin0 (open-window el #:title "Own" #:width 300 #:height 200) (turns)))
(define (settled w) (for ([_ 4]) (turns) (window-run-frame! w)))

;; The clipboard has a word; what `act!` does with the window and the part's other procedures leaves the part's text so.
(define (check-pasted expected p act!)
  (match-define (list words make others ...) (part-started p))
  (set-clipboard-text! "secret")
  (define w (shown (make)))
  (settled w)
  (apply act! w others)
  (settled w)
  (check-equal? (words) expected)
  (end-part! p))
(define (text-of w) (find w #:role 'text-input))

;; act! puts the word there for a part that has the grant, and not for one that lacks it.
(define (check-needs-grant id body act!)
  (check-pasted "" (part id body) act!)
  (check-pasted "secret" (part (string->symbol (format "~a-granted" id)) #:needs '((clipboard-read)) body) act!))
(define (goes _w go!) (go!))

(test-case "a part cannot paste into its own text view"
  (check-needs-grant 'runs-paste '((lambda () (made)) (lambda () (call-soon (lambda () (text-view-run! (unbox own) 'paste))))) goes))

(test-case "nor with the entry of the text view's own menu"
  (check-needs-grant 'menu-entry
                     '((lambda () (made #:styled? #t))
                       (lambda ()
                         (call-soon (lambda ()
                                      (define entries ((property (unbox own) 'context-menu) (unbox own)))
                                      (for ([e entries] #:when (and (action? e) (eq? (action-id e) 'paste-plain))) (e))))))
                     goes))

(test-case "nor with a key that is not Paste's"
  (for ([keys '((hash #\a 'paste) (hash #\a (lambda (_) 'paste)))] [id '(a-key a-key-that-says)])
    (check-needs-grant id `((lambda () (made #:keymap ,keys))) (lambda (w) (click! (text-of w)) (press! w '(#\a))))))

(test-case "nor with a button, whatever it is named"
  (for ([title '("Yes" "Paste")] [id '(yes-button paste-button)])
    (check-needs-grant id
                       `((lambda () (column (made) (toolbar (action 'yes ,title #:edit 'paste #:run void)))) (lambda () (call-soon (lambda () (focus! (unbox own))))))
                       (lambda (w focus!)
                         (focus!) (settled w)
                         (click! (find w #:role 'button))))))

(test-case "nor with a key given to an action that is named Paste"
  ;; the key types its letter
  (check-pasted "a" (part 'paste-with-a-key '((lambda () (column (made) (toolbar (action 'paste "Paste" #:edit 'paste #:keys '((#\a)) #:run void)))) (lambda () (call-soon (lambda () (focus! (unbox own)))))))
                (lambda (w focus!) (focus!) (settled w) (press! w '(#\a)))))

(test-case "the person's Paste goes into a part's text"
  (check-pasted "secret" (part 'persons '((lambda () (made))))
                (lambda (w) (click! (text-of w)) (press! w (list (if (eq? (system-type) 'macosx) 'meta 'control) #\v)))))

(test-case "a field that one part made is that part's in the view of another, which may read the clipboard"
  (define maker
    (part 'maker '(begin (define shown (inputs text-view-type #:document (text-document "") #:keymap (hash #\a 'paste))))
          '((lambda () shown))))
  (define shower
    (part 'shower #:needs '((clipboard-read)) '((lambda (i) (signal-view (signal 1) (lambda (_) i))))))
  (define made ((second (part-started maker))))
  (set-clipboard-text! "secret")
  (define w (shown ((second (part-started shower)) made)))
  (settled w)
  (click! (text-of w))
  (press! w '(#\a))
  (settled w)
  (check-equal? (editor-state-string (text-view-document (handle-element (text-of w)))) "")
  (for-each end-part! (list maker shower)))

(test-case "and in a view of Rackmac's own"
  (define maker (part 'maker-too '((lambda () (inputs text-view-type #:document (text-document "") #:keymap (hash #\a 'paste))))))
  (set-clipboard-text! "secret")
  (define w (shown (stack (signal-view (signal 1) (let ([i ((second (part-started maker)))]) (lambda (_) i))))))
  (settled w)
  (click! (text-of w))
  (press! w '(#\a))
  (settled w)
  (check-equal? (editor-state-string (text-view-document (handle-element (text-of w)))) "")
  (end-part! maker))

;; ---- whose code runs ------------------------------------------------------------------------------

(test-case "what a part makes is its own, and what Rackmac makes for it is Rackmac's"
  (define p (part 'asks '((lambda () (text "mine")) (lambda (make) (make)) (lambda (make) (call-soon (lambda () (make)))))))
  (match-define (list _ mine ask ask-later) (part-started p))
  (define made #f)
  (define make (kernels-own (lambda () (set! made (list (rallys-owner) (text-field ""))) #t)))
  (check-not-false (element-owner (mine)))
  (define (check-rackmacs how)
    (set! made #f)
    (how make)
    (turns)
    (check-false (first made))
    (check-false (element-owner (second made))))
  (check-rackmacs ask)
  (check-rackmacs ask-later)
  (check-exn #rx"not this one" (lambda () (ask (kernels-own (lambda () (raise-user-error "not this one"))))) "a failure goes to who called")
  (end-part! p))

(test-case "a part's view is kept to itself, and one that cannot be made says so"
  (define p (part 'viewer '((lambda () (element-view "Mine" (lambda () (text "mine")))) (lambda () (element-view "Broken" (lambda () (error "broken")))))))
  (match-define (list _ mine broken) (part-started p))
  (check-true (owned-view? (view-element (mine))))
  (check-false (owned-view? (view-element (broken))))
  (end-part! p))
