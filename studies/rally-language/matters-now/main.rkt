#lang rackmac/part
;; The panel Matters: time in tenths of an hour for each matter, and what it comes to.
(require rackmac/elements rackmac/shell racket/list racket/string)
(provide start)

(define (start _grants)
  (void (register! 'panel 'matters (panel "Matters" 'right (element-view "Matters" matters-view)))))

(struct matter (name tenths))
(define (hours tenths) (format "~a.~a h" (quotient tenths 10) (remainder tenths 10)))

(define (matters-view)
  (define matters (signal '()))
  (define typed (signal ""))
  (define rate (signal 200))
  (define problem
    (computed (lambda ()
                (define name (string-trim (signal-ref typed)))
                (and (findf (lambda (m) (string=? (matter-name m) name)) (signal-ref matters))
                     (format "There is a matter “~a” already." name)))))
  (define ready? (computed (lambda () (and (not (signal-ref problem)) (not (string=? (string-trim (signal-ref typed)) ""))))))
  (define total (signal-map (lambda (all) (for/sum ([m (in-list all)]) (matter-tenths m))) matters))
  (define (add!)
    (when (signal-peek ready?)
      (signal-update! matters (lambda (all) (append all (list (matter (string-trim (signal-peek typed)) 0)))))
      (signal-set! typed "")))
  (define (change! name tenths)
    (signal-update! matters (lambda (all) (for/list ([m (in-list all)]) (if (string=? (matter-name m) name) (matter name (max 0 (+ (matter-tenths m) tenths))) m)))))
  (define (remove! name) (signal-update! matters (lambda (all) (filter (lambda (m) (not (string=? (matter-name m) name))) all))))
  (define (matter-row first-one)
    (define name (matter-name first-one))
    (define tenths (signal-map (lambda (all) (let ([m (findf (lambda (m) (string=? (matter-name m) name)) all)]) (if m (matter-tenths m) 0))) matters))
    (row #:gap 6 #:align 'center
         (text name #:grow 1)
         (text (signal-map hours tenths))
         (button "−" #:name (format "Less for ~a" name) #:enabled? (signal-map positive? tenths) #:action (lambda () (change! name -1)))
         (button "+" #:name (format "More for ~a" name) #:action (lambda () (change! name 1)))
         (icon-button 'dismiss #:name (format "Remove ~a" name) #:action (lambda () (remove! name)))))
  (column #:padding 10 #:gap 8 #:align 'stretch
          (row #:gap 6 #:align 'center
               (text-field typed #:name "New matter" #:placeholder "New matter" #:grow 1 #:on-change (lambda (s) (signal-set! typed s)) #:on-enter (lambda _ (add!)))
               (button "Add" #:enabled? ready? #:action add!))
          (text (signal-map (lambda (p) (or p "")) problem) #:foreground 'error #:visible? (signal-map (lambda (p) (and p #t)) problem) #:wrap? #t)
          (keyed-view matters #:key matter-name #:gap 4 #:align 'stretch matter-row)
          (row #:gap 6 #:align 'center
               (text "Rate")
               (number-field rate #:name "Rate" #:min 0 #:width 80 #:on-change (lambda (n) (signal-set! rate n)))
               (text (computed (lambda () (format "~a, ~a" (hours (signal-ref total)) (quotient (* (signal-ref total) (signal-ref rate)) 10)))) #:grow 1 #:align 'end))))
