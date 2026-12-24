#lang racket/base
;; The invoker's log, the third of the kernel's boxes (docs/KERNEL.md §2 rule 3): strikes by key, and the recent reports.
;; Any thread may add to it, so an update is a compare-and-set that is tried again.
(require racket/treelist)
(provide strike! strikes-of forget-strikes! keep-report! recent-reports)

(struct log (strikes reports) #:authentic)
(define the-log (box (log (hash) (treelist))))
(define (update! f)
  (let retry ()
    (define old (unbox the-log))
    (define new (f old))
    (if (box-cas! the-log old new) new (retry))))

;; Records a strike and gives how many there are, this one included, within the last `within` ms (#f: since the start).
(define (strike! key now #:within [within 60000])
  (define (recent times) (if within (filter (lambda (t) (<= (- now t) within)) times) times))
  (length (hash-ref (log-strikes (update! (lambda (l)
                                            (log (hash-update (log-strikes l) key (lambda (ts) (cons now (recent ts))) '())
                                                 (log-reports l)))))
                    key)))
(define (forget-strikes! key)
  (void (update! (lambda (l) (log (hash-remove (log-strikes l) key) (log-reports l))))))
(define (strikes-of key) (hash-ref (log-strikes (unbox the-log)) key '()))

(define report-limit 200)
(define (keep-report! r)
  (void (update! (lambda (l)
                   (define all (treelist-add (log-reports l) r))
                   (log (log-strikes l) (if (> (treelist-length all) report-limit) (treelist-rest all) all))))))
;; Newest first.
(define (recent-reports n)
  (define all (log-reports (unbox the-log)))
  (define len (treelist-length all))
  (reverse (treelist->list (treelist-drop all (max 0 (- len n))))))
