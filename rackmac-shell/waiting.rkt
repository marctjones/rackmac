#lang racket/base
;; What a person did to a document that the kernel's loop has not come to yet, since a command holds it (rackmac #932). A queue is a value, and every
;; step gives the next one: the window adds to it, the loop takes from it, and whoever comes first moves it past what others did to the document.
;;
;; The first change is for the document as it is, and each other one for what the one before it gives. So the text that the person sees is the
;; document with all of them made. When what is under them changes, the text they see does too: that change is `over` here.
(require racket/contract/base racket/list
         "../rackmac-kernel/part/documents.rkt"
         (only-in "../rackmac-kernel/part/text.rkt" change? change-apply change-rebase document-change? document-change-edits)
         (only-in "../rally/rally/editor.rkt" change-map-selection))
(provide
 (contract-out
  [no-queue queue?]
  [queue? (-> any/c boolean?)]
  [queue-empty? (-> queue? boolean?)]
  [queue-changes (-> queue? (listof change?))]
  [queue-has? (-> queue? exact-integer? boolean?)]
  [queue-selections (-> queue? hash?)]                         ; view -> what is selected in it, in the text that the person sees
  [queue-select (-> queue? any/c any/c queue?)]
  [queue-add (-> queue? exact-positive-integer? change? queue?)]
  ;; This one's turn has come: whoever changes the document in this run makes it.
  [queue-begin (-> queue? exact-positive-integer? any/c queue?)]
  ;; Of each: the next queue, and the changes to what the person sees, in order; or two #f when the kinds of change cannot be told apart.
  [queue-past (-> queue? commit? (values (or/c #f queue?) (or/c #f (listof change?))))]
  [queue-without (-> queue? exact-positive-integer? any/c (values (or/c #f queue?) (or/c #f (listof change?))))]   ; and without those before it; the document's value
  ;; A number for the content that the person sees. It is none that a document counts to by itself, and is another one whenever that content is.
  [queue-content-version (-> queue? exact-nonnegative-integer? exact-positive-integer?)]
  [waiting-content-version? (-> (or/c #f exact-nonnegative-integer?) boolean?)]
  ;; When this commit made the first that waits just as it was asked for: the number that the content of its version had while it waited. Else #f.
  [queue-number-of (-> queue? commit? (or/c #f exact-positive-integer?))]
  [change-over (-> change? (listof change?) (or/c #f change?))]))

;; id: grows with each. run: the number of the command's run that makes it, or #f.
(struct waiting (id change run) #:transparent)
(struct queue (all selections) #:transparent)
(define no-queue (queue '() (hasheqv)))
(define (queue-empty? q) (null? (queue-all q)))
(define (queue-changes q) (map waiting-change (queue-all q)))
(define (queue-has? q id) (and (memv id (map waiting-id (queue-all q))) #t))

(define (queue-add q id change) (struct-copy queue q [all (append (queue-all q) (list (waiting id change #f)))]))
(define (queue-select q view selection) (struct-copy queue q [selections (hash-set (queue-selections q) view selection)]))
(define (queue-begin q id run)
  (struct-copy queue q [all (for/list ([w (in-list (queue-all q))]) (if (= (waiting-id w) id) (struct-copy waiting w [run run]) w))]))

(define (queue-past q c)
  (define change (commit-change c))
  (define all (queue-all q))
  (cond
    [(null? all) (values q (list change))]
    [(its-turn? (first all) c)
     (define asked (waiting-change (first all)))
     (define left (struct-copy queue q [all (rest all)]))
     (if (same-edits? asked change) (values left '()) (made-otherwise left asked c))]
    [else (over-all q (list change))]))
;; It became another change, such as a line break that begins an item of a list. What was typed after it is after what it became.
(define (made-otherwise left asked c)
  (define-values (_after back) (change-apply asked (commit-before c)))
  (define-values (without overs) (over-all left (list back)))
  (define-values (next more) (if without (over-all without (list (commit-change c)) #:first? #t) (values #f #f)))
  (values next (and next (append overs more))))
(define (its-turn? w c) (and (waiting-run w) (eqv? (waiting-run w) (commit-run c))))
(define (same-edits? a b) (and (document-change? a) (document-change? b) (equal? (document-change-edits a) (document-change-edits b))))

(define (queue-without q id value)
  (let loop ([q q] [overs '()])
    (define all (queue-all q))
    (cond
      [(or (null? all) (> (waiting-id (first all)) id)) (values q overs)]
      [else
       (define-values (_after back) (change-apply (waiting-change (first all)) value))
       (define-values (next over) (over-all (struct-copy queue q [all (rest all)]) (list back)))
       (if next (loop next (append overs over)) (values #f #f))])))

;; Moves all that waits past the changes, which come one after the other, and those past what waits. first?: what the changes put in goes before what
;; waits for the same place.
(define (over-all q changes #:first? [first? #f])
  (for/fold ([q q] [overs '()]) ([change (in-list changes)] #:break (not q))
    (define-values (moved over)
      (for/fold ([moved '()] [over change]) ([w (in-list (queue-all q))] #:break (not over))
        (define-values (its next)
          (if first?
              (let-values ([(next its) (change-rebase over (waiting-change w))]) (values its next))
              (change-rebase (waiting-change w) over)))
        (values (if its (cons (struct-copy waiting w [change its]) moved) moved) (and its next))))
    (if over
        (values (queue (reverse moved) (for/hasheqv ([(view selection) (in-hash (queue-selections q))]) (values view (change-map-selection over selection))))
                (append overs (list over)))
        (values #f #f))))

(define (change-over change overs)
  (for/fold ([change change]) ([over (in-list overs)] #:break (not change))
    (define-values (moved _over) (change-rebase change over))
    moved))

;; The last one's id tells what was typed. When a change is made just as it was asked for, one less waits and the document is one version further.
(define (queue-content-version q version) (content-number (waiting-id (last (queue-all q))) (+ version (length (queue-all q)))))
(define (content-number id version) (+ (* (expt 2 40) id) version))
(define (waiting-content-version? n) (and n (>= n (expt 2 40))))
(define (queue-number-of q c)
  (define its (and (pair? (queue-all q)) (first (queue-all q))))
  (and its (its-turn? its c) (same-edits? (waiting-change its) (commit-change c)) (content-number (waiting-id its) (commit-version c))))
