#lang racket/base
;; Files of Numbers, Pages and Keynote for the tests, made here: none is from Apple's programs.
(require racket/list "../main.rkt")
(provide ref some-damage package cell table numbers-file runs numbers date geometry pages-file keynote-file placeholder text-shape)

(define (ref . numbers) (for/list ([n (in-list numbers)]) `((1 ,n))))      ; the values of a field that names objects
;; data: (list number name bytes). damage: done to the objects before they are put in the package.
(define (package objects #:data [data '()] #:damage [damage values])
  (iwork-bytes (append (list (cons "Index/Document.iwa" (damage (pack-objects (append objects (list (list 999 11006 `((4 ,@(for/list ([d data]) `((1 ,(first d)) (3 ,(second d)) (4 ,(second d)))))))))))))
                       (for/list ([d data]) (cons (string-append "Data/" (second d)) (third d))))))

;; The bytes of a cell. said: bit -> bytes, or a number of four bytes.
(define (cell kind . said)
  (define all (sort (let loop ([l said]) (if (null? l) '() (cons (cons (first l) (second l)) (loop (cddr l))))) < #:key car))
  (apply bytes-append (bytes 5 kind 0 0 0 0 0 0) (integer->integer-bytes (for/sum ([s all]) (expt 2 (car s))) 4 #f #f)
         (for/list ([s all]) (if (bytes? (cdr s)) (cdr s) (integer->integer-bytes (cdr s) 4 #f #f)))))

;; The objects of a table, from one number on. rows: (list row (cons column cell) ...). lists: field of the store -> entries; more: more fields of the table.
(define (table from name rows columns said #:lists [lists '()] #:more [more '()] #:store [store '()] #:wide? [wide? #t])
  (define tiles (group-by (lambda (r) (quotient (car r) 256)) said))
  (define (row-info r)
    (define-values (all places) (for/fold ([all #""] [places (hash)]) ([c (sort (cdr r) < #:key car)]) (values (bytes-append all (cdr c)) (hash-set places (car c) (bytes-length all)))))
    `((1 ,(remainder (car r) 256)) (2 ,(length (cdr r))) (6 ,all) (8 ,wide?)
      (7 ,(apply bytes-append (for/list ([c columns]) (define at (hash-ref places c #f)) (integer->integer-bytes (if at (if wide? (quotient at 4) at) -1) 2 #t #f))))))
  (append
   (list (list from 6000 `((2 ,@(ref (+ from 1)))))
         (list (+ from 1) 6001
               `((1 "id") (6 ,rows) (7 ,columns) (8 ,name) ,@more
                 (4 (,@store (3 ((2 256) (1 ,@(for/list ([t tiles] [i (in-naturals)]) `((1 ,(quotient (car (first t)) 256)) (2 ((1 ,(+ from 10 i)))))))))
                             ,@(for/list ([l lists] [i (in-naturals)]) `(,(car l) ,@(ref (+ from 40 i)))))))))
   (for/list ([t tiles] [i (in-naturals)]) (list (+ from 10 i) 6002 `((5 ,@(map row-info t)))))
   (for/list ([l lists] [i (in-naturals)]) (list (+ from 40 i) 6005 `((3 ,@(cdr l)))))))

;; sheets: (list name number of each thing on it ...).
(define (numbers-file sheets objects #:root [root '()] #:damage [damage values])
  (package #:damage damage
           (append (list (list 1 1 `((1 ,@(apply ref (for/list ([_ sheets] [i (in-naturals)]) (+ 2 i)))) ,@root)))
                   (for/list ([s sheets] [i (in-naturals)]) (list (+ 2 i) 2 `((1 ,(car s)) (2 ,@(apply ref (cdr s))))))
                   objects)))

;; So many letters of it changed. The first four of a part and its length are left, so that what is read is not only the message that it is damaged.
(define ((some-damage most) b)
  (define out (bytes-copy b))
  (for ([_ (add1 (random most))]) (bytes-set! out (+ 12 (random (- (bytes-length b) 12))) (random 256)))
  out)

;; What is said of a text from a letter on: (list letter number-of-an-object), or (list letter number).
(define (runs . all) `((1 ,@(for/list ([r all]) `((1 ,(first r)) ,@(if (second r) `((2 ((1 ,(second r))))) '()))))))
(define (numbers . all) `((1 ,@(for/list ([r all]) `((1 ,(first r)) (2 ,(second r)) (3 0))))))
(define (date seconds) `((1 ,(vector seconds))))
(define (geometry x y w h) `((1 ((1 ,x) (2 ,y))) (2 ((1 ,w) (2 ,h)))))

;; text: the fields of the text that runs through it. floating: for each page the numbers of what stands on it.
(define (pages-file objects #:text [text '()] #:floating [floating '()] #:data [data '()] #:damage [damage values])
  (package #:data data #:damage damage
           (append `((1 10000 ((4 ((1 2))) (3 ((1 3))))) (2 2001 ,text) (3 10012 ((1 ,@(for/list ([p floating] [i (in-naturals)]) `((1 ,i) (4 ,@(for/list ([n p]) `((1 ((1 ,n)))))))))))) objects)))

;; Slides have the numbers 100, 200 and so on, and their nodes one more. slides: (list hidden? field ...), with the fields of each slide.
(define (keynote-file slides objects #:data [data '()] #:damage [damage values])
  (define nodes (for/list ([_ slides] [i (in-naturals 1)]) (+ 1 (* 100 i))))
  (package #:data data #:damage damage
           (append `((1 1 ((2 ((1 2))) (3 ()))) (2 2 ((3 ((2 ,@(apply ref nodes)))) (4 ((1 800.0) (2 600.0))))))
                   (append* (for/list ([s slides] [n nodes]) (list `(,n 4 ((2 ((1 ,(sub1 n)))) (4 ,(car s)))) `(,(sub1 n) 5 ,(cdr s)))))
                   objects)))
;; The fields of a shape with text; path: those of its form. more: fields of what is drawn.
(define (text-shape place text #:style [style #f] #:path [path '()] #:more [more '()])
  `((1 ((1 ((1 ,place) ,@more)) ,@(if style `((2 ((1 ,style)))) '()) (3 ,path))) ,@(if text `((4 ((1 ,text)))) '())))
(define (placeholder kind place text #:style [style #f]) `((1 ,(text-shape place text #:style style)) (2 ,kind)))
