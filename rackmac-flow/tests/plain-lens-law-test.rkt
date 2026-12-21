#lang racket/base
;; The plain-text lens keeps the state-lens laws (rackmac-lens/state.rkt, rackmac#727) on generated
;; files: mixed line endings, no ending at the end, empty lines, text that is not UTF-8. Bytes go back
;; exactly; GetPut gives the same tree; PutGet holds for edits plain text can show (paragraph text,
;; paragraphs added and removed), compared as text.
(require rackunit rackcheck racket/list "../main.rkt" "../../rackmac-lens/main.rkt" "../../rackmac-lens/state.rkt")

(define gen:file
  (gen:frequency
   `((8 . ,(gen:map (gen:list (gen:one-of (list #"a" #"b c" #"\xc3\xa9" #"\n" #"\r\n" #"\r" #"")) #:max-length 8)
                    (lambda (parts) (apply bytes-append parts))))
     (1 . ,(gen:map (gen:list (gen:integer-in 0 255) #:max-length 8) (lambda (bs) (apply bytes bs)))))))

;; An edit plain text can show: one paragraph's text changes, or a paragraph is added or removed.
(define (edit rng d)
  (define bs (flow-doc-blocks d))
  (define fresh (flow-fresh-id d))
  (define (p id s) (para id (hasheq) 'body (if (string=? s "") '() (list (run s no-marks)))))
  (cond
    [(or (null? bs) (not (para? (car bs)))) (make-flow-doc (list (p fresh "new")))]
    [else
     (define i (random (length bs) rng))
     (case (random 3 rng)
       [(0) (make-flow-doc (list-set bs i (p (node-id (list-ref bs i)) (format "edited ~a" (random 9 rng)))))]
       [(1) (make-flow-doc (append (take bs i) (list (p fresh "")) (drop bs i)))]
       [else (make-flow-doc (append (take bs i) (drop bs (add1 i))))])]))

(define (laws files)
  (append
   (round-trip-failures #:corpus (for/list ([f (in-list files)] [i (in-naturals)]) (cons i f))
                        #:read read-plain #:write write-plain)
   (state-lens-law-failures #:corpus (map read-plain files)
                            #:get (lambda (t) (flow-view-doc (flow-lens-get plain-lens t)))
                            #:put (lambda (t d) (flow-lens-put plain-lens t d))
                            #:edit edit #:seed 727 #:edits 5
                            #:view=? (lambda (a b) (equal? (flow-text a) (flow-text b))))))

(test-case "the plain-text lens keeps its laws on generated files"
  (check-property (make-config #:tests 300 #:seed 727)
                  (property ([files (gen:list gen:file #:max-length 4)])
                    (define fs (laws files))
                    (check-true (null? fs) (if (null? fs) "" (lens-failure->string (car fs)))))))
