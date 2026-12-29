#lang racket/base
;; A program that stands in for one that reads PDF: it speaks the messages of docs/PDF.md, and its files are lists.
;;
;;   %PDF-stand-in
;;   ((password "secret") (restricted "copy" ...) (labels "i" ...) (turns) (outline (1 "One" 0 #f) ...) (changes "highlight" "note") (signatures "broken") (old-content) (unrestrict) (passes-over) (old-program) (page 612 792 item ...) ...)
;;
;; item: (words "Hello" x y), each letter 6 wide and 10 high; (link (left top right bottom) page top) or (link box "address") or (link box); (color r g b), what the page is
;; filled with, (mark "m1" "highlight" (left top right bottom) "its text" "who made it" (r g b)), with the name of the mark that it answers after that, and (part r g b left top right bottom), what a part of it is; or what it does when the page is drawn: (crash), (hang), (slow seconds), (lie), (hog). (crash-once file) crashes unless that file is there, which it makes: in no sandbox.
(require json racket/file racket/list racket/match racket/runtime-path "../wire.rkt")
(provide stand-in-file stand-in-program)
(define-runtime-path stand-in-program "stand-in.rkt")
(define (stand-in-file . said) (string->bytes/utf-8 (format "%PDF-stand-in\n~s" said)))

(define-values (letter-w letter-h) (values 6 10))
(define (named what said) (filter (lambda (v) (and (pair? v) (eq? (car v) what))) said))

(define (serve in out)
  (define said #f)       ; the file with its changes
  (define opened #f)     ; and as it was
  (define (page n) (list-ref (named 'page said) n))
  ;; A place on the page that the question is about, as it is with its turn: a quarter to the right puts the left bottom corner at the left top.
  (define ((turner q) box)
    (match-define (list _ w h _ ...) (page (hash-ref q 'page)))
    (match-define (list left top right bottom) box)
    (case (hash-ref q 'turn 0)
      [(0) box] [(90) (list (- h bottom) left (- h top) right)] [(180) (list (- w right) (- h bottom) (- w left) (- h top))] [(270) (list top (- w right) bottom (- w left))]))
  (define (signatures) (match (named 'signatures said) [(list (list _ s)) s] [_ "none"]))
  (define (answer id object [rest #""]) (write-message out (hash-set object 'id id) rest))
  (let loop ()
    (define-values (q rest) (read-message in #:json 1000000 #:rest 1000000000))
    (unless (eof-object? q)
      (define id (hash-ref q 'id 0))
      (define (its key) (hash-ref q key #f))
      (case (if (and said (pair? (named 'old-program said)) (member (its 'ask) '("marks" "change" "save"))) "what is that" (its 'ask))
        [("open")
         (define file (with-handlers ([exn:fail? (lambda (_) #f)]) (read (open-input-bytes (cadr (regexp-match #rx#"^%PDF-stand-in\n(.*)$" rest))))))
         (define password (and (list? file) (match (named 'password file) [(list (list _ p)) p] [_ ""])))
         (cond [(not (list? file)) (answer id (hasheq 'error "damaged"))]
               [(not (equal? password (its 'password))) (answer id (hasheq 'error "password"))]
               [else (set! said file)
                     (set! opened file)
                     (answer id (hasheq 'program "stand-in 1" 'unrestrict (pair? (named 'unrestrict file)) 'labels (let ([all (append-map cdr (named 'labels file))]) (if (null? all) (json-null) all)) 'turns (pair? (named 'turns file)) 'changes (append-map cdr (named 'changes file)) 'restricted (append-map cdr (named 'restricted file)) 'pages (for/list ([p (in-list (named 'page said))]) (list (second p) (third p)))))])]
        [("words")
         (define all (for/list ([w (in-list (named 'words (page (its 'page))))] [n (in-naturals)]) (cons (zero? n) w)))
         (define-values (letters places)
           (for/fold ([letters '()] [places '()] #:result (values (apply string-append (reverse letters)) (apply append (reverse places)))) ([w (in-list all)])
             (match-define (list first? _ s x y) w)
             (define (at i) ((turner q) (list (+ x (* i letter-w)) y (+ x (* (add1 i) letter-w)) (+ y letter-h))))
             (values (list* s (if first? "" "\n") letters)
                     (list* (append* (for/list ([i (in-range (string-length s))]) (at i))) (if first? '() (list 0 0 0 0)) places))))
         (answer id (hasheq 'text letters) (reals->bytes places))]
        [("links")
         (answer id (hasheq 'links (for/list ([l (in-list (named 'link (page (its 'page))))])
                                     (match l
                                       [(list _ box (? string? address)) (hasheq 'boxes (list ((turner q) box)) 'address address)]
                                       [(list _ box to top) (hasheq 'boxes (list ((turner q) box)) 'page to 'top (or top (json-null)))]
                                       [(list _ box) (hasheq 'boxes (list ((turner q) box)) 'other "launch")]))))]
        [("outline")
         (answer id (hasheq 'outline (for*/list ([o (in-list (named 'outline said))] [h (in-list (cdr o))])
                                       (match-define (list level title to top) h)
                                       (hasheq 'level level 'title title 'page (or to (json-null)) 'top (or top (json-null))))))]
        [("marks")
         (answer id (hasheq 'marks (for/list ([m (in-list (named 'mark (page (its 'page))))])
                                     (match-define (list* _ name kind box text author (list r g b) to) m)
                                     (hasheq 'reply-to (if (pair? to) (car to) (json-null)) 'mark name 'kind kind 'boxes (list ((turner q) box)) 'text text 'author author 'color (apply string-append "#" (for/list ([c (list r g b)]) (string-append (if (< c 16) "0" "") (number->string c 16))))))))]
        [("change")
         (define-values (new wrong)
           (for/fold ([file opened] [wrong #f]) ([c (in-list (its 'changes))] [i (in-naturals)] #:break wrong)
             (define after (changed file c))
             (if (string? after) (values file (hasheq 'error "failed" 'change i 'why after)) (values after #f))))
         (cond [wrong (answer id wrong)]
               [else (define before said)
                     (set! said new)
                     (answer id (hasheq 'pages (for/list ([p (in-list (named 'page said))]) (list (second p) (third p))) 'signatures (signatures)
                                        'changed (for/list ([a (in-list (named 'page before))] [b (in-list (named 'page said))] [i (in-naturals)] #:unless (equal? a b)) i)))])]
        [("save")
         (cond
           [(or (not (its 'unrestrict)) (pair? (named 'passes-over said)))
            (answer id (hasheq 'signatures (signatures) 'old-content (pair? (named 'old-content said))) (apply stand-in-file said))]
           [(null? (named 'unrestrict said)) (answer id (hasheq 'error "unsupported"))]
           [else (answer id (hasheq 'unrestricted #t 'signatures (if (equal? (signatures) "none") "none" "broken"))
                         (apply stand-in-file (filter (lambda (v) (not (memq (car v) '(restricted unrestrict signatures)))) said)))])]
        [("draw") (draw id (page (its 'page)) (its 'scale) (its 'x) (its 'y) (its 'width) (its 'height) (turner q) answer)]
        [else (answer id (hasheq 'error "unsupported"))])
      (loop))))

;; The file after a change, or why it cannot be.
(define (changed file c)
  (define (its key) (hash-ref c key #f))
  (define pages (named 'page file))
  (define (with-page n p) (append (filter (lambda (v) (not (eq? (car v) 'page))) file) (list-set pages n p)))
  (define (add n mark) (if (< n (length pages)) (with-page n (append (list-ref pages n) (list mark))) "no-such-page"))
  (define at (index-where pages (lambda (p) (assoc-mark (its 'mark) p))))
  (define (color s) (for/list ([i '(1 3 5)]) (string->number (substring s i (+ i 2)) 16)))
  (define (replaced to)
    (if at (with-page at (append-map (lambda (v) (if (and (pair? v) (eq? (car v) 'mark) (equal? (second v) (its 'mark))) (to v) (list v))) (list-ref pages at))) "no-such-mark"))
  (case (its 'do)
    [("highlight") (add (its 'page) (list 'mark (its 'mark) "highlight" (first (its 'boxes)) (its 'text) (or (its 'author) "") (color (its 'color))))]
    [("note") (add (its 'page) (list 'mark (its 'mark) "note" (list (its 'x) (its 'y) (+ (its 'x) 18) (+ (its 'y) 18)) (its 'text) (or (its 'author) "") '(255 200 0)))]
    [("set-mark") (replaced (lambda (v) (list (list-set v 4 (its 'text)))))]
    [("remove-mark") (if at (with-page at (without (list (its 'mark)) (list-ref pages at))) "no-such-mark")]
    [else "unsupported"]))
;; A page without these marks, and without those that answer them.
(define (without names page)
  (define-values (gone kept) (partition (lambda (v) (and (pair? v) (eq? (car v) 'mark) (or (member (second v) names) (and (= (length v) 8) (member (eighth v) names))))) page))
  (if (null? gone) kept (without (map second gone) kept)))
(define (assoc-mark name page) (findf (lambda (v) (and (pair? v) (eq? (car v) 'mark) (equal? (second v) name))) page))

(define (draw id page scale left top w h turned answer)
  (define (does? what) (pair? (named what page)))
  (define pixels (make-bytes (* 4 w h) 255))
  (define (fill! from-x from-y far-x far-y color)
    (match-define (list x y to-x to-y) (turned (list from-x from-y far-x far-y)))
    (for* ([row (in-range (max 0 (- (whole (* scale y)) top)) (min h (- (whole (* scale to-y)) top)))]
           [column (in-range (max 0 (- (whole (* scale x)) left)) (min w (- (whole (* scale to-x)) left)))])
      (define at (* 4 (+ column (* row w))))
      (for ([c (in-list color)] [i (in-naturals)]) (bytes-set! pixels (+ at i) c))))
  (for ([c (in-list (named 'color page))]) (fill! 0 0 (second page) (third page) (cdr c)))
  (for ([p (in-list (named 'part page))]) (match-let ([(list _ r g b left top right bottom) p]) (fill! left top right bottom (list r g b))))
  (for ([m (in-list (named 'mark page))]) (match-let ([(list _ _ _ (list left top right bottom) _ _ rgb) m]) (fill! left top right bottom rgb)))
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
