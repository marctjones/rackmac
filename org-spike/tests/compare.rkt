#lang racket/base
;; Compares the reading of parser.rkt with the trees that Emacs made (dump.el).
;;   racket compare.rkt [-v N] ENTITIES FILE TREE [FILE TREE ...]
;; ENTITIES: a file with the names of Org's characters, one in a line, or "none".
(require racket/file racket/list racket/match racket/port racket/string "../parser.rkt")
(provide label without-blank-paragraphs emacs-tree differences same-shape read-org normal)

;; Emacs's nil is an empty list for tags and #f elsewhere.
(define (fact v) (match v ['nil #f] ['t #t] ['() #f] [_ v]))
(define (emacs-tree path)
  (call-with-input-file path
    (lambda (in)
      (read-line in)
      (define text (port->string in))
      (let convert ([t (read (open-input-string text))])
        (match-define (list* type b e cb ce blank facts children) t)
        (node type b e (fact cb) (fact ce) blank (map fact (if (list? facts) facts '())) (map convert children))))))
(define (names->entity? path)
  (define names (if (equal? path "none") (hash) (for/hash ([l (in-list (file->lines path))]) (values l #t))))
  (lambda (name) (hash-ref names name #f)))
(define (read-org path entity?)
  (define s (string-replace (call-with-input-file path port->string) "\r\n" "\n"))   ; as Emacs opens it
  (document-tree (read-document s (struct-copy settings default-settings [entity? entity?]))))

(define (normal n) (map (lambda (f) (if (null? f) #f f)) (node-facts n)))
(define (label n) (list (node-type n) (node-begin n) (node-end n) (node-inside n) (node-inside-end n) (node-blank n) (normal n)))
(define (same-shape a b) (equal? (label a) (label b)))
;; Emacs makes a paragraph of the blank lines that begin a block; it holds nothing and we leave it out.
(define (without-blank-paragraphs n s)
  (define (nothing? c) (and (eq? (node-type c) 'paragraph) (regexp-match? #px"^[ \t\n]*$" (substring s (node-begin c) (node-end c)))))
  (struct-copy node n [children (for/list ([c (in-list (node-children n))] #:unless (nothing? c)) (without-blank-paragraphs c s))]))
;; The nodes that stand in one tree and not in the other, as (list 'emacs|'ours node).
(define (differences theirs ours)
  (define (flat n) (cons n (append-map flat (node-children n))))
  (define a (flat theirs))
  (define b (flat ours))
  (define (table l) (for/fold ([h (hash)]) ([n (in-list l)]) (hash-update h (label n) add1 0)))
  (define in-a (table a))
  (define in-b (table b))
  (define (missing l other who) (for/list ([n (in-list l)] #:unless (hash-ref other (label n) #f)) (list who n)))
  (values (sort (append (missing a in-b 'emacs) (missing b in-a 'ours)) < #:key (lambda (d) (node-begin (cadr d)))) (length a)))

(module+ main
  (define args (vector->list (current-command-line-arguments)))
  (define-values (limit rest) (if (equal? (car args) "-v") (values (string->number (cadr args)) (cddr args)) (values 5 args)))
  (define entity? (names->entity? (car rest)))
  (define wrong
    (let loop ([l (cdr rest)] [wrong 0])
      (match l
        ['() wrong]
        [(list* file tree more)
         (define s (string-replace (call-with-input-file file port->string) "\r\n" "\n"))
         (define-values (found total) (differences (without-blank-paragraphs (emacs-tree tree) s) (read-org file entity?)))
         (printf "~a ~a: ~a nodes, ~a differences\n" (if (null? found) "same" "DIFF") (let-values ([(_b n _d) (split-path file)]) n) total (length found))
         (for ([d (in-list (take found (min limit (length found))))])
           (define n (cadr d))
           (printf "   ~a ~s ~s\n" (car d) (label n) (substring s (min (string-length s) (node-begin n)) (min (string-length s) (node-end n) (+ 70 (node-begin n))))))
         (loop more (+ wrong (length found)))])))
  (exit (if (zero? wrong) 0 1)))
