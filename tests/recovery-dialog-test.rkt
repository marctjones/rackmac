#lang racket/base
;; The Recover Documents dialog on Rally (rackmac/ui/recovery-dialog.rkt): driven headless, by keys and
;; clicks on its tree, with no window and racket/gui never loaded.
(require rackunit racket/list
         "../rackmac/ui/recovery-dialog.rkt"
         "../rally/element.rkt" "../rally/geom.rkt" "../rally/controls/simple.rkt"
         "../rally/theme/default.rkt" "../rally/host/headless.rkt")

(define rows '(("a" "One — Plain Text") ("b" "Two — Plain Text")))
(define (open rows)
  (define answer #f)
  (define tree (recovery-view rows #:done (lambda (d) (set! answer d))))
  (values tree (make-headless tree #:width 460 #:height 200 #:theme light-theme) (lambda () answer)))
(define (keyed tree k) (findf (lambda (e) (eq? (element-key e) k)) (element-descendants tree)))
(define (click! hl el)
  (define b (element-absolute-bounds el))
  (headless-click! hl (+ (rect-x b) 8) (+ (rect-y b) (/ (rect-h b) 2))))
(define (sorted d) (sort d string<? #:key car))

(test-case "OK restores every document by default"
  (define-values (tree hl answer) (open rows))
  (click! hl (keyed tree 'ok))
  (check-equal? (sorted (answer)) '(("a" . restore) ("b" . restore))))

(test-case "a checkbox turns one document to Discard"
  (define-values (tree hl answer) (open rows))
  (check-true (checkbox? (keyed tree 'b)))
  (click! hl (keyed tree 'b))
  (click! hl (keyed tree 'ok))
  (check-equal? (sorted (answer)) '(("a" . restore) ("b" . discard))))

(test-case "Return answers as OK does, even from a checkbox"
  (define-values (tree hl answer) (open rows))
  (click! hl (keyed tree 'a))
  (headless-key! hl 'enter)
  (check-equal? (sorted (answer)) '(("a" . discard) ("b" . restore))))

(test-case "a stray Space before anything has the keyboard turns no Restore off"
  (define-values (tree hl answer) (open rows))
  (headless-key! hl #\space)
  (headless-key! hl 'escape)
  (check-equal? (sorted (answer)) '(("a" . restore) ("b" . restore))))

(test-case "one document gets the singular sentence"
  (define-values (tree hl answer) (open '(("a" "One — Plain Text"))))
  (check-not-false (findf (lambda (e) (and (text? e) (regexp-match? #rx"this document" (property e 'text))))
                          (element-descendants tree))))
