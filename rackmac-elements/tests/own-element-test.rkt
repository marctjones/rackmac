#lang racket/base
;; What a part gives a type of element of its own runs as that part, whoever calls it (own-element.rkt). It ran as the kernel once, which is held to no grant.
(require "../../rackmac-shell/tests/isolated.rkt" rackunit racket/list racket/match
         (only-in "../../rally/rally/element.rkt" property)
         (only-in "../../rally/rally/main.rkt" open-window)
         (only-in "../../rally/rally/test.rkt" click! find window-run-frame!)
         "../../rackmac-kernel/main.rkt" "../../rackmac-shell/tests/support.rkt")
(start-shell!)

;; start-work is for a part's own code alone, and so tells it from the kernel's.
(define part
  (load-approved!
   (part-folder 'own-element '((needs (view elements))) '(require rackmac/elements) '(provide start)
                '(define heard (make-hasheq))
                '(define number #f)
                '(define (note! what) (hash-set! heard what (with-handlers ([exn:fail? exn-message]) (sync (start-work void)) 'the-part)))
                '(define-element own-box
                   #:properties (properties [said (lambda () (note! 'default))] [on-said void] [number 1 #:contract (lambda (v) (note! 'contract) (number? v))])
                   #:intrinsic (lambda (_el) (note! 'intrinsic) (size 60 60))
                   #:paint (lambda (_el _canvas _w _h) (set! number (format-number 12)) (note! 'paint))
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
                         (lambda () (for/list ([(what by) (in-hash heard)]) (cons what by))) (lambda () number))))))
(match-define (list made heard number) (part-started part))

(test-case "the hooks, the defaults, the contracts and the callbacks run as the part"
  (define w (open-window (made) #:title "Own" #:width 200 #:height 200))
  (window-run-frame! w)
  (click! (find w #:role 'image))
  (define all (heard))
  (check-equal? (sort (map car all) symbol<?) '(callback contract default event intrinsic paint))
  (check-equal? (remove-duplicates (map cdr all)) '(the-part))
  (check-equal? (number) "12" "how the system writes a number is no file of the part's"))
