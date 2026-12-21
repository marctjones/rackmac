#lang racket/base
;; Random texts, edits and workspace changes for the kernel's properties.
(require rackcheck racket/list "../main.rkt")
(provide gen:text gen:edits gen:text-value gen:workspace-change gen:document-workspace apart?)

(define gen:text (gen:string (gen:choice gen:char-alphanumeric (gen:one-of (string->list " \né😀"))) #:max-length 30))

;; Edits of a text of this length: ordered, and none touching the next.
(define (gen:edits len)
  (gen:let ([cuts (gen:list (gen:integer-in 0 len) #:max-length 6)] [inserts (gen:list (gen:string gen:char-alphanumeric #:max-length 4) #:max-length 3)])
    (let loop ([cuts (remove-duplicates (sort cuts <))] [inserts inserts] [end -1])
      (cond [(or (null? cuts) (null? (cdr cuts)) (null? inserts)) '()]
            [(<= (car cuts) end) (loop (cdr cuts) inserts end)]
            [else (cons (list (car cuts) (cadr cuts) (car inserts)) (loop (cddr cuts) (cdr inserts) (cadr cuts)))]))))

(define gen:text-value (gen:map gen:text make-text-value))

;; Whether no edit of one touches an edit of the other, so that their order cannot matter.
(define (apart? as bs)
  (for*/and ([a (in-list as)] [b (in-list bs)]) (or (< (second a) (first b)) (< (second b) (first a)))))

;; A workspace with two documents and a view of each, made by transactions.
(define (apply-all w . changes)
  (for/fold ([w w]) ([c (in-list changes)])
    (define-values (next _inverse) (apply-transaction w (make-transaction 'workspace c #:base (workspace-version w))))
    next))
(define gen:document-workspace
  (gen:let ([a gen:text-value] [b gen:text-value])
    (define w (apply-all (current-workspace) (open-change 'text a #f) (open-change 'text b (string->path "/tmp/b.txt"))))
    (define refs (for/list ([r (in-list (workspace-refs w))]) r))
    (apply-all w (view-change 'one (make-view-state (first refs))) (view-change 'two (make-view-state (second refs))) (focus-change 'one))))
(define (workspace-refs w) (sort (remove settings-docref (hash-keys (workspace-documents w))) < #:key equal-hash-code))

(define (gen:workspace-change w)
  (define gen:ref (gen:one-of (workspace-refs w)))
  (gen:choice
   (gen:map gen:text-value (lambda (v) (open-change 'text v #f)))
   (gen:map gen:ref close-change)
   (gen:map gen:ref (lambda (r) (view-change 'three (make-view-state r #:presentation 'formatted))))
   (gen:const (view-change 'one #f))
   (gen:const (focus-change 'two))
   (gen:const (focus-change #f))
   (gen:map gen:natural layout-change)
   (gen:map gen:text (lambda (s) (message-change (make-message s))))
   (gen:map gen:ref (lambda (r) (saved-change r 0)))
   (gen:map gen:ref (lambda (r) (source-change r (string->path "/tmp/c.txt"))))
   (gen:let ([r (gen:one-of (append (workspace-refs w) '(one two)))] [on? gen:boolean]) (mode-change r 'focus on?))))
