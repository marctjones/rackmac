#lang racket/base
;; Whether a text is being laid out for paper now (printing.rkt), and which. An element in a text, such as a table of a note, asks for the view it is in and for the look of the text
;; there; on paper it is in no window, and both are what is said here.
;;
;; A page is drawn at once, so there an element cannot wait for what is read or worked out elsewhere. It asks with paper-answer, and shows nothing yet when that gives #f. What
;; was asked is found out, and then the pages are made again.
(require racket/contract/base (only-in "../rackmac-kernel/main.rkt" view-id? workspace?))
(provide (contract-out
          [make-paper (-> view-id? workspace? any/c for-paper?)]           ; the text-look of the page (look.rkt)
          [for-paper? (-> any/c boolean?)]
          [for-paper-view (-> for-paper? view-id?)]
          [for-paper-workspace (-> for-paper? workspace?)]      ; as it was when somebody asked for the pages, whatever is typed since
          [for-paper-look (-> for-paper? any/c)]
          [current-paper (-> (or/c #f for-paper?))]
          [call-on-paper (-> for-paper? (-> any) any)]          ; what it calls is laid out for that paper
          ;; ask: is given a procedure that takes the answer, on the window's thread; an answer is anything but #f. key: what is asked, for equal?.
          [paper-answer (-> for-paper? any/c (-> (-> any/c any) any) any/c)]
          ;; Finds out what was asked and has no answer yet: #f when there is nothing, or else done is called once all of it is there.
          [find-answers! (-> for-paper? (-> any) boolean?)]))
(struct for-paper (view workspace look answers asked))    ; both by key, and mutable: only the window's thread has them
(define (make-paper view w look) (for-paper view w look (make-hash) (make-hash)))
;; Not a parameter: an element of a part's is laid out as the part, and what it asks for here is then done by the kernel, on a thread and from parameters of its own. Elements are
;; only laid out in one place at a time.
(define at-hand #f)
(define (current-paper) at-hand)
(define (call-on-paper p thunk)
  (define before at-hand)
  (dynamic-wind (lambda () (set! at-hand p)) thunk (lambda () (set! at-hand before))))

(define (paper-answer p key ask)
  (hash-ref (for-paper-answers p) key (lambda () (hash-set! (for-paper-asked p) key ask) #f)))
(define (find-answers! p done)
  (define asked (hash->list (for-paper-asked p)))
  (hash-clear! (for-paper-asked p))
  (define left (length asked))
  (for ([a (in-list asked)])
    ((cdr a) (lambda (answer)
               (unless (hash-has-key? (for-paper-answers p) (car a))
                 (hash-set! (for-paper-answers p) (car a) answer)
                 (set! left (sub1 left))
                 (when (zero? left) (done))))))
  (pair? asked))
