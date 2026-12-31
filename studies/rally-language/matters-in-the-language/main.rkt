#lang rackmac/part
;; The panel Matters: time in tenths of an hour for each matter, and what it comes to.
(require rackmac/elements rackmac/live rackmac/shell racket/list racket/string)
(provide start)

(define (start _grants)
  (void (register! 'panel 'matters (panel "Matters" 'right (element-view "Matters" (lambda () (matters-view)))))))

(struct matter (name tenths))
(define (hours tenths) (format "~a.~a h" (quotient tenths 10) (remainder tenths 10)))

(part (matters-view)
  (state matters '())
  (state typed "")
  (state rate 200)
  (derive name (string-trim typed))
  (derive problem (and (findf (lambda (m) (string=? (matter-name m) name)) matters)
                        (format "There is a matter “~a” already." name)))
  (derive ready? (and (not problem) (not (string=? name ""))))
  (derive total (for/sum ([m (in-list matters)]) (matter-tenths m)))
  (define (add!)
    (when ready?
      (set! matters (append matters (list (matter name 0))))
      (set! typed "")))
  (define (change! m tenths)
    (define new (matter (matter-name m) (+ (matter-tenths m) tenths)))
    (set! matters (for/list ([one (in-list matters)]) (if (eq? one m) new one))))
  (column #:padding 10 #:gap 8 #:align 'stretch
          (row #:gap 6 #:align 'center
               (text-field typed #:name "New matter" #:placeholder "New matter" #:grow 1 #:on-enter (lambda _ (add!)))
               (button "Add" #:enabled? ready? #:action add!))
          (when problem (text problem #:foreground 'error #:wrap? #t))
          (each ([m matters]) #:key (matter-name m) #:gap 4 #:align 'stretch
            (row #:gap 6 #:align 'center
                 (text (matter-name m) #:grow 1)
                 (text (hours (matter-tenths m)))
                 (button "−" #:name (format "Less for ~a" (matter-name m)) #:enabled? (positive? (matter-tenths m)) #:action (lambda () (change! m -1)))
                 (button "+" #:name (format "More for ~a" (matter-name m)) #:action (lambda () (change! m 1)))
                 (icon-button 'dismiss #:name (format "Remove ~a" (matter-name m)) #:action (lambda () (set! matters (remq m matters))))))
          (row #:gap 6 #:align 'center
               (text "Rate")
               (number-field rate #:name "Rate" #:min 0 #:width 80)
               (text (format "~a, ~a" (hours total) (quotient (* total rate) 10)) #:grow 1 #:align 'end))))
