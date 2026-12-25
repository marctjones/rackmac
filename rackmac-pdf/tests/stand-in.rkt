#lang racket/base
;; A program that stands in for one that reads PDF: it speaks the messages of docs/PDF.md, and its files are lists.
;;
;;   %PDF-stand-in
;;   ((password "secret") (restricted "copy" ...) (outline (1 "One" 0 #f) ...) (page 612 792 item ...) ...)
;;
;; item: (words "Hello" x y), each letter 6 wide and 10 high; (link (left top right bottom) page top) or (link box "address") or (link box); (color r g b), what the page is
;; filled with; or what it does when the page is drawn: (crash), (hang), (slow seconds), (lie), (hog). (crash-once file) crashes unless that file is there, which it makes: in no sandbox.
(require json racket/file racket/list racket/match racket/runtime-path "../wire.rkt")
(provide stand-in-file stand-in-program)
(define-runtime-path stand-in-program "stand-in.rkt")
(define (stand-in-file . said) (string->bytes/utf-8 (format "%PDF-stand-in\n~s" said)))

(define-values (letter-w letter-h) (values 6 10))
(define (named what said) (filter (lambda (v) (and (pair? v) (eq? (car v) what))) said))

(define (serve in out)
  (define said #f)
  (define (page n) (list-ref (named 'page said) n))
  (define (answer id object [rest #""]) (write-message out (hash-set object 'id id) rest))
  (let loop ()
    (define-values (q rest) (read-message in #:json 1000000 #:rest 1000000000))
    (unless (eof-object? q)
      (define id (hash-ref q 'id 0))
      (define (its key) (hash-ref q key #f))
      (case (its 'ask)
        [("open")
         (define file (with-handlers ([exn:fail? (lambda (_) #f)]) (read (open-input-bytes (cadr (regexp-match #rx#"^%PDF-stand-in\n(.*)$" rest))))))
         (define password (and (list? file) (match (named 'password file) [(list (list _ p)) p] [_ ""])))
         (cond [(not (list? file)) (answer id (hasheq 'error "damaged"))]
               [(not (equal? password (its 'password))) (answer id (hasheq 'error "password"))]
               [else (set! said file)
                     (answer id (hasheq 'program "stand-in 1" 'restricted (append-map cdr (named 'restricted file)) 'pages (for/list ([p (in-list (named 'page said))]) (list (second p) (third p)))))])]
        [("words")
         (define all (for/list ([w (in-list (named 'words (page (its 'page))))] [n (in-naturals)]) (cons (zero? n) w)))
         (define-values (letters places)
           (for/fold ([letters '()] [places '()] #:result (values (apply string-append (reverse letters)) (apply append (reverse places)))) ([w (in-list all)])
             (match-define (list first? _ s x y) w)
             (define (at i) (list (+ x (* i letter-w)) y (+ x (* (add1 i) letter-w)) (+ y letter-h)))
             (values (list* s (if first? "" "\n") letters)
                     (list* (append* (for/list ([i (in-range (string-length s))]) (at i))) (if first? '() (list 0 0 0 0)) places))))
         (answer id (hasheq 'text letters) (reals->bytes places))]
        [("links")
         (answer id (hasheq 'links (for/list ([l (in-list (named 'link (page (its 'page))))])
                                     (match l
                                       [(list _ box (? string? address)) (hasheq 'boxes (list box) 'address address)]
                                       [(list _ box to top) (hasheq 'boxes (list box) 'page to 'top (or top (json-null)))]
                                       [(list _ box) (hasheq 'boxes (list box) 'other "launch")]))))]
        [("outline")
         (answer id (hasheq 'outline (for*/list ([o (in-list (named 'outline said))] [h (in-list (cdr o))])
                                       (match-define (list level title to top) h)
                                       (hasheq 'level level 'title title 'page (or to (json-null)) 'top (or top (json-null))))))]
        [("draw") (draw id (page (its 'page)) (its 'scale) (its 'x) (its 'y) (its 'width) (its 'height) answer)]
        [else (answer id (hasheq 'error "unsupported"))])
      (loop))))

(define (draw id page scale left top w h answer)
  (define (does? what) (pair? (named what page)))
  (define pixels (make-bytes (* 4 w h) 255))
  (define (fill! x y to-x to-y color)
    (for* ([row (in-range (max 0 (- (whole (* scale y)) top)) (min h (- (whole (* scale to-y)) top)))]
           [column (in-range (max 0 (- (whole (* scale x)) left)) (min w (- (whole (* scale to-x)) left)))])
      (define at (* 4 (+ column (* row w))))
      (for ([c (in-list color)] [i (in-naturals)]) (bytes-set! pixels (+ at i) c))))
  (for ([c (in-list (named 'color page))]) (fill! 0 0 (second page) (third page) (cdr c)))
  (for ([v (in-list (named 'words page))])
    (match-define (list _ s x y) v)
    (for ([c (in-string s)] [i (in-naturals)] #:unless (char=? c #\space)) (fill! (+ x (* i letter-w)) y (+ x (* i letter-w) letter-w -1) (+ y letter-h) '(0 0 0))))
  (for ([c (in-list (named 'crash-once page))] #:unless (file-exists? (second c))) (display-to-file "" (second c)) (exit 3))
  (for ([s (in-list (named 'slow page))]) (sleep (second s)))
  (cond [(does? 'crash) (exit 3)]
        [(does? 'hang) (let loop () (loop))]
        [(does? 'hog) (let loop ([all '()]) (loop (cons (make-bytes 10000000 1) all)))]
        [(does? 'lie) (answer id (hasheq) (subbytes pixels 0 40))]
        [else (answer id (hasheq) pixels)]))
(define (whole v) (inexact->exact (round v)))

(module+ main (serve (current-input-port) (current-output-port)))
