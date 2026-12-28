#lang racket/base
;; What a part gives a type of element of its own runs as that part, whoever calls it (own-element.rkt). It ran as the kernel once, which is held to no grant.
(require "../../rackmac-shell/tests/isolated.rkt" rackunit racket/list racket/match
         (only-in "../../rally/rally/element.rkt" property)
         (only-in "../../rally/rally/main.rkt" call-now open-window)
         (only-in "../../rally/rally/test.rkt" click! find window-run-frame!)
         "../../rackmac-kernel/main.rkt" "../../rackmac-shell/tests/support.rkt")
(start-shell!)

;; start-work is for a part's own code alone, and so tells it from the kernel's.
(define part
  (load-approved!
   (part-folder 'own-element '((needs (view elements))) '(require rackmac/elements) '(provide start)
                '(define heard (make-hasheq))
                '(define (note! what) (hash-set! heard what (with-handlers ([exn:fail? exn-message]) (sync (start-work void)) 'the-part)))
                '(define-element own-box
                   #:properties (properties [said (lambda () (note! 'default))] [on-said void] [number 1 #:contract (lambda (v) (note! 'contract) (number? v))])
                   #:intrinsic (lambda (_el) (note! 'intrinsic) (size 60 60))
                   #:paint (lambda (_el _canvas _w _h) (note! 'paint))
                   #:on-event (lambda (el e)
                                (when (pointer-event? e)
                                  (note! 'event)
                                  ((property el 'said))
                                  (run-callback! el 'on-said 'words))
                                #f)
                   #:hit (lambda (_el _x _y) #t)
                   #:role 'image)
                '(define (start grants)
                   (list (lambda () (own-box #:number 2 #:on-said (lambda (_) (note! 'callback))))
                         (lambda () (for/list ([(what by) (in-hash heard)]) (cons what by))))))))
(match-define (list made heard) (part-started part))

(test-case "the hooks, the defaults, the contracts and the callbacks run as the part"
  (define w (open-window (made) #:title "Own" #:width 200 #:height 200))
  (window-run-frame! w)
  (click! (find w #:role 'image))
  (define all (heard))
  (check-equal? (sort (map car all) symbol<?) '(callback contract default event intrinsic paint))
  (check-equal? (remove-duplicates (map cdr all)) '(the-part)))

(test-case "what a part left for later is dropped when it has ended, and is no failure"
  (define leaving
    (load-approved!
     (part-folder 'leaves-work '((needs (view elements))) '(require rackmac/elements) '(provide start)
                  '(define done '())
                  '(define (start grants)
                     (list (lambda () (call-soon (lambda () (set! done (cons 'soon done)))) (call-after 1 (lambda () (set! done (cons 'after done)))) (void))
                           (lambda () done))))))
  (match-define (list leave! done) (part-started leaving))
  (leave!)
  (until "both" (lambda () (= (length (done)) 2)))
  (define failures (make-log-receiver (current-logger) 'warning))
  (leave!)
  (end-part! leaving)
  (sleep 0.01)
  (turns 5)
  (check-equal? (let loop () (match (sync/timeout 0 failures) [#f '()] [(vector _ words _ _) (cons words (loop))])) '()))
