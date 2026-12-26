#lang racket/base
;; Files of Numbers as the sheets of rackmac-sheets. Each table is one: Numbers puts several of them on a sheet, beside pictures, charts and text, and that is
;; not how a table shows here. Nothing is worked out: a formula shows what Numbers had for it.
(require racket/contract/base racket/list racket/string "../rackmac-sheets/main.rkt" "main.rkt" "tables.rkt" "words.rkt")
(provide (contract-out
          [check-numbers (-> bytes? any)]                                                     ; quick; exn:fail:user says for the person why it cannot be opened
          [read-numbers (->* (bytes?) (#:most-cells exact-positive-integer?) (listof sheet?))]
          [empty-numbers-bytes (-> bytes?)]))

(define max-tables 2000)
(define (check-numbers bs) (check-iwork bs 'numbers))

(define (read-numbers bs #:most-cells [most 2000000])
  (define k (open-iwork bs))
  (unless (eq? 'numbers (iwork-program k)) (check-numbers bs))
  (define root (iwork-root k))
  (define left (make-purse most))
  (define shared (message-in root 8))
  (define customs (custom-formats k (list (named-in k root 9) (named-in k shared 7) (named-in k shared 12))))
  (define tables
    (for*/list ([s (in-list (references-in root 1))])
      (define m (object k s))
      (define all (drawn-in k (references-in m 2)))
      (define-values (its others) (partition (lambda (n) (eqv? table-type (object-type k n))) all))
      (list (string-in m 1 "Sheet") its (beside k others))))
  (define names (make-hash))
  (define sheets
    (for*/list ([t (in-list tables)] [n (in-list (second t))] [_ (in-range 1)] #:when (< (hash-count names) max-tables))
      (define its (if (null? (cdr (second t))) (first t) (string-append (first t) " \u2013 " (table-name k n))))
      (define name (let loop ([name its] [i 2]) (if (hash-has-key? names name) (loop (format "~a ~a" its i) (add1 i)) name)))
      (hash-set! names name #t)
      (table->sheet k n name customs left (third t))))
  (define bare (for/list ([t (in-list tables)] #:when (null? (second t))) (first t)))
  (cond [(null? sheets) (raise-user-error "This file has no tables. Its pictures, charts and text are not shown by Rackmac.")]
        [(null? bare) sheets]
        [else (define more (list (format "These sheets have no tables, and are not shown: ~a." (string-join bare ", "))))
              (for/list ([s (in-list sheets)]) (struct-copy sheet s [notes (append (sheet-notes s) more)]))]))

;; What is in groups too.
(define group-type 3008)
(define (drawn-in k numbers)
  (let loop ([numbers numbers] [depth 20])
    (append* (for/list ([n (in-list numbers)]) (if (and (eqv? group-type (object-type k n)) (positive? depth)) (loop (references-in (object k n) 2) (sub1 depth)) (list n))))))
(define (beside k others)
  (define types (remove-duplicates (map (lambda (n) (object-type k n)) others)))
  (define words (string-join (filter (lambda (s) (not (string=? s ""))) (for/list ([n (in-list others)] #:when (eqv? 2011 (object-type k n))) (shape-words k n))) " / "))
  (append (if (memv 5021 types) '("The charts beside this table are not shown.") '())
          (if (string=? words "") '() (list (string-append "The text beside this table says: " (if (> (string-length words) 600) (string-append (substring words 0 600) "\u2026") words))))
          (if (null? (remv* '(5021 2011) types)) '() '("The pictures and drawings beside this table are not shown."))))

;; A file with one empty table.
(define (empty-numbers-bytes)
  (define (ref n) `((1 ,n)))
  (iwork-bytes
   (list (cons "Index/Document.iwa"
               (pack-objects `((1 1 ((1 ,(ref 2))))
                               (2 2 ((1 "Sheet 1") (2 ,(ref 3))))
                               (3 ,table-type ((2 ,(ref 4))))
                               (4 6001 ((1 "1") (4 ()) (6 1) (7 1) (8 "Table 1")))))))))
