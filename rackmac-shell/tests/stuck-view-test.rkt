#lang racket/base
;; A part whose view does not come back is ended there, and the window goes on (rackmac #940): in what a button does, in what draws, and in what
;; gives Rally a value. After the third time the part is off.
(require "isolated.rkt" "support.rkt" rackunit racket/list
         (only-in "../../rally/rally/main.rkt" signal-peek) (only-in "../../rally/rally/test.rkt" click! find find-all window-run-frame!)
         "../../rackmac-kernel/main.rkt" "../files.rkt" "../window.rkt" "../workspace.rkt")

(start-shell!)
(define shell (open-shell!))
(turns)
(define view (open-file! (put! "note.txt" "text")))
(define (frame!) (turns) (window-run-frame! shell))
(define (ended) (for/list ([r (in-list (recent-reports 100))] #:when (regexp-match? #rx"was ended after [0-9]+ ms, since it held the window" (report-message r))) r))
(define (off? id) (for/or ([r (in-list (recent-reports 100))]) (regexp-match? (format "^~a was turned off" id) (report-message r))))
;; A part with a panel of this name, which shows. gives: the body of what makes the element.
(define (with-panel id gives body #:callback-ms [callback-ms 400])
  (define p
    (load-approved!
     (part-folder id '((needs (view elements))) '(require rackmac/elements rackmac/shell) '(provide start)
                  `(define (forever) (forever))
                  `(define (start grants) (register! 'panel ',id (panel "Stuck" 'right (element-view "Stuck" (lambda () ,gives)))))) #:callback-ms callback-ms))
  (run-from-window! view 'show-panel id)
  (body p))
(define (still-works?)
  (define before (string-length (text-in view)))
  (void (run! view 'edit-text '((0 0 "x"))))
  (= (string-length (text-in view)) (add1 before)))

(test-case "what a button does is ended, and the button is there for another try"
  (with-panel 'stuck-button '(button "Hang" #:action (lambda () (forever)))
    (lambda (p)
      (until "the button" (lambda () (pair? (find-all shell #:name "Hang"))))
      (click! (find shell #:name "Hang"))
      (frame!)
      (check-equal? (length (ended)) 1)
      (check-true (still-works?))
      (click! (find shell #:name "Hang"))
      (frame!)
      (check-equal? (length (ended)) 2)
      (check-false (off? 'stuck-button))
      (end-part! p))))

(test-case "one that catches the break is ended all the same"
  (with-panel 'stubborn '(button "Hang" #:action (lambda () (let loop ([n 0]) (when (< n 2) (with-handlers ([void void]) (forever)) (loop (add1 n))))))
    (lambda (p)
      (until "the button" (lambda () (pair? (find-all shell #:name "Hang"))))
      (click! (find shell #:name "Hang"))
      (frame!)
      (check-true (still-works?))
      (end-part! p))))

(test-case "a drawing that never ends is ended, and the third time turns its part off"
  (define before (length (ended)))
  (with-panel 'stuck-drawing '(canvas (lambda (g w h look) (forever)) #:width 50 #:height 50)
    (lambda (_)
      (for ([n (in-range 1 4)])
        (until "the drawing to be ended" (lambda () (window-run-frame! shell) (>= (- (length (ended)) before) n)))
        (check-true (still-works?))
        ;; hidden and shown it is drawn anew
        (when (< n 3) (for ([_ 2]) (run-from-window! view 'show-panel 'stuck-drawing) (turns))))
      (until "the part to be off" (lambda () (off? 'stuck-drawing))))))

;; How often a loop goes round in this many milliseconds of a thread's own time.
(define (rounds-in ms)
  (define (worked) (current-process-milliseconds (current-thread)))
  (define start (worked))
  (let more ([n 0]) (if (< (- (worked) start) ms) (more (+ n (let loop ([k 100000]) (if (zero? k) 100000 (loop (sub1 k)))))) n)))

(test-case "one that comes back, but late, is only told of, and the third in a minute turns its part off"
  (define before (length (ended)))
  (with-panel 'late-button `(button "Wait" #:action (lambda () (let loop ([k ,(rounds-in 200)]) (unless (zero? k) (loop (sub1 k)))))) #:callback-ms 20
    (lambda (_)
      (until "the button" (lambda () (pair? (find-all shell #:name "Wait"))))
      (for ([n 3])
        (check-false (off? 'late-button))
        (click! (find shell #:name "Wait"))
        (frame!)
        (check-true (still-works?)))
      (until "the part to be off" (lambda () (off? 'late-button)))
      (check-equal? (length (ended)) before "it was not broken off"))))

(test-case "so is one that is late because it waits, once it took ten times as long as it may work"
  (define before (length (ended)))
  (with-panel 'waiting-button '(button "Wait" #:action (lambda () (sleep 0.4))) #:callback-ms 20
    (lambda (_)
      (until "the button" (lambda () (pair? (find-all shell #:name "Wait"))))
      (for ([n 3])
        (check-false (off? 'waiting-button))
        (click! (find shell #:name "Wait"))
        (frame!)
        (check-true (still-works?)))
      (until "the part to be off" (lambda () (off? 'waiting-button)))
      (check-equal? (length (ended)) before "it was not broken off"))))

(test-case "what gives a value is ended too"
  (define before (length (ended)))
  (with-panel 'stuck-value '(text (computed (lambda () (forever) "never")))
    (lambda (p)
      (until "it to be ended" (lambda () (frame!) (> (length (ended)) before)))
      (check-true (still-works?))
      (end-part! p))))
(close-all!)
