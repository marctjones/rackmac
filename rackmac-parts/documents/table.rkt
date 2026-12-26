#lang rackmac/part
;; The table of open documents as a value, from each number to its record, and the steps that make the next one. Pure. What
;; kind of value a document is, only its changes know. 'next is the number of the next one opened: no number is used twice.
(require racket/list rackmac/documents rackmac/text)
(provide table-record table-open table-change-kind table-close table-commit table-take-back commits-since)

(define (table-record table number)
  (or (hash-ref table number #f) (raise-arguments-error 'documents "the document is not open" "document" number)))

(define (table-open table kind value)
  (define number (hash-ref table 'next 1))
  (values (hash-set* table number (record kind value 0 '() 0) 'next (add1 number)) number))

(define (table-change-kind table number kind)
  (define r (table-record table number))
  (hash-set table number (record kind (record-value r) (record-version r) (record-log r) (record-logged r))))

;; from: who, run and time, as in a commit.
(define (table-close table number from)
  (define r (table-record table number))
  (values (hash-remove table number) (made number r #f #f #f (hasheq 'purpose 'background) from)))

(define (made number r change inverse after note from)
  (commit number (add1 (record-version r)) change inverse (record-value r) after note (first from) (second from) (third from)))

;; The next table and the commit, or two #f: the document moved on and the change cannot follow it, or a filter refused it.
;; filter: value and change -> change or #f.
(define (table-commit table number e from filter)
  (define r (table-record table number))
  (define moved (bring-up-to-date (edit-change e) (commits-since r (edit-base e))))
  (define change (and moved (filter (record-value r) moved)))
  (if change (add table number r change (edit-note e) from) (values #f #f)))

(define (add table number r change note from)
  (define-values (after inverse) (change-apply change (record-value r)))
  (define c (made number r change inverse after note from))
  (values (hash-set table number (logged r c)) c))

;; The change moved past what was committed since it was made, or #f.
(define (bring-up-to-date change missed)
  (and missed
       (for/fold ([change change]) ([c (in-list missed)] #:break (not change))
         (define-values (moved _past) (change-rebase change (commit-change c) (commit-inverse c)))
         moved)))

;; Oldest first; #f when the log no longer has them all, or the document has not come so far.
(define (commits-since r version)
  (define missing (- (record-version r) version))
  (and (<= 0 missing (record-logged r)) (reverse (take (record-log r) missing))))

;; The log is cut to its size when it is twice that, so that a commit does not pay for it each time.
(define log-size 10000)
(define (logged r c)
  (define n (add1 (record-logged r)))
  (define log (cons c (record-log r)))
  (define full? (>= n (* 2 log-size)))
  (record (record-kind r) (commit-after c) (commit-version c) (if full? (take log log-size) log) (if full? log-size n)))

;; What a run changed, changed back, newest first in each document. Nothing else commits while a command runs; should
;; something have, a change that cannot be told from it stays. The second time there is nothing to do.
(define (table-take-back table run from)
  (define-values (next commits)
    (for*/fold ([table table] [commits '()])
               ([number (in-list (remq 'next (hash-keys table)))] [c (in-list (record-log (hash-ref table number)))]
                #:when (and (eqv? (commit-run c) run) (not (taken-back? (hash-ref table number) c))))
      (define r (hash-ref table number))
      ;; the log grows as they are taken back: only what others did after c is in the way
      (define others (filter (lambda (d) (not (or (eqv? (commit-run d) run) (eqv? (car (takes-back d)) run)))) (commits-since r (commit-version c))))
      (define change (bring-up-to-date (commit-inverse c) others))
      (define-values (next made) (if change (add table number r change (taking-back c) from) (values #f #f)))
      (if next (values next (cons made commits)) (values table commits))))
  (values (and (pair? commits) next) (reverse commits)))
(define (taking-back c) (hasheq 'purpose 'background 'label "Stop" 'takes-back (cons (commit-run c) (commit-version c))))
;; The run and the version that a commit takes back. Only the kernel asks for it, so nobody else's note counts.
(define (takes-back c) (or (and (eq? (commit-by c) 'kernel) (hash-ref (commit-note c) 'takes-back #f)) '(#f . #f)))
(define (taken-back? r c) (for/or ([d (in-list (commits-since r (commit-version c)))]) (eqv? (cdr (takes-back d)) (commit-version c))))
