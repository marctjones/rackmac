#lang racket/base
;; Plain text as a flowing-text format: the smallest whole example of the three layers (a format
;; library's reader and writer, its tree, and a lens to the model), and the lens a .txt file opens and
;; exports through.
;;
;; The tree keeps each line's own line ending, so a file with mixed endings, or none at the end, writes
;; back byte for byte. Bytes that are not UTF-8 are kept whole: the document shows one island, and put
;; gives them back while the island is untouched.
;;
;; get: one body paragraph per line, the line's number (from 1) as its id. put: the text blocks of the
;; body in reading order, one line each; a paragraph that was a line keeps that line's ending, a new one
;; takes the file's first ending. Marks, roles and layers have nowhere to go in plain text.
(require racket/list racket/string racket/match racket/contract/base
         "model.rkt" "tree.rkt" "lens.rkt")

(provide
 (struct-out plain-text) (struct-out plain-line) (struct-out plain-bytes)
 (contract-out
  [read-plain (-> bytes? (or/c plain-text? plain-bytes?))]
  [write-plain (-> (or/c plain-text? plain-bytes?) bytes?)]
  [plain-lens flow-lens?]))

;; lines: (listof plain-line). text: the line without its ending. eol: "\n", "\r\n", "\r", or "" for a
;; last line with no ending.
(struct plain-text (lines) #:transparent)
(struct plain-line (text eol) #:transparent)
;; Bytes that are not UTF-8, kept as they are.
(struct plain-bytes (bytes) #:transparent)

(define (read-plain bs)
  (define s (with-handlers ([exn:fail:contract? (lambda (_) #f)]) (bytes->string/utf-8 bs)))
  (cond
    [(not s) (plain-bytes bs)]
    [else
     (define parts (regexp-match* #rx"([^\r\n]*)(\r\n|\n|\r|$)" s #:match-select cdr))
     ;; regexp-match* also matches the empty string at the very end: drop it, and the empty last line
     ;; after a final ending (the ending belongs to the line before it).
     (define lines (for/list ([p (in-list parts)]) (plain-line (first p) (second p))))
     (plain-text (let loop ([ls lines])
                   (match ls
                     ['() '()]
                     [(list (plain-line "" "")) '()]
                     [(cons l rest) (cons l (loop rest))])))]))

(define (write-plain t)
  (match t
    [(plain-bytes bs) bs]
    [(plain-text lines)
     (string->bytes/utf-8 (string-append* (for/list ([l (in-list lines)]) (string-append (plain-line-text l) (plain-line-eol l)))))]))

(define (plain-get t)
  (match t
    [(plain-bytes bs)
     (flow-view (make-flow-doc (list (island 1 (hasheq) 'bytes "This file is not UTF-8 text; it is kept as it is." bs)))
                (list (flow-loss 1 'encoding "The file is not UTF-8 text, so it is shown as one block and saved unchanged.")))]
    [(plain-text lines)
     (flow-view (make-flow-doc (for/list ([l (in-list lines)] [i (in-naturals 1)])
                                 (define s (plain-line-text l))
                                 (para i (hasheq) 'body (if (string=? s "") '() (list (run s no-marks))))))
                '())]))

(define (plain-put t d)
  (match t
    [(plain-bytes bs)
     #:when (match (flow-doc-blocks d) [(list (island 1 _ 'bytes _ (== bs))) #t] [_ #f])
     t]
    [_
     (define old (if (plain-text? t) (plain-text-lines t) '()))
     (define default-eol (or (for/first ([l (in-list old)] #:unless (string=? (plain-line-eol l) "")) (plain-line-eol l)) "\n"))
     (define ends-with-newline? (or (null? old) (not (string=? (plain-line-eol (last old)) ""))))
     (define blocks (flow-text-blocks (struct-copy flow-doc d [notes '()])))
     (define n (length blocks))
     (plain-text
      (for/list ([b (in-list blocks)] [k (in-naturals 1)])
        (define id (node-id b))
        (define eol (if (<= 1 id (length old)) (plain-line-eol (list-ref old (sub1 id))) default-eol))
        (plain-line (flow-block-text b)
                    (cond [(< k n) (if (string=? eol "") default-eol eol)]
                          [ends-with-newline? (if (string=? eol "") default-eol eol)]
                          [else ""]))))]))

(define plain-lens
  (make-flow-lens #:name 'plain-text #:get plain-get #:put plain-put #:capabilities '(put-structure)))

(module+ test
  (require rackunit)
  (for ([s (in-list (list #"" #"a" #"a\n" #"a\r\nb\rc\n\n" #"\n\n" #"x\xff\xfe"))])
    (check-equal? (write-plain (read-plain s)) s "byte round trip")
    (define t (read-plain s))
    (check-equal? (flow-lens-put plain-lens t (flow-view-doc (flow-lens-get plain-lens t))) t "GetPut"))
  (define t (read-plain #"one\r\ntwo"))
  (check-equal? (flow-text (flow-view-doc (flow-lens-get plain-lens t))) "one\ntwo")
  (define d (flow-view-doc (flow-lens-get plain-lens t)))
  (define d2 (flow-doc (append (flow-doc-blocks d) (list (para 9 (hasheq) 'body (list (run "three" no-marks)))))
                       '() (hash) (hash) (hasheq)))
  (check-equal? (write-plain (flow-lens-put plain-lens t d2)) #"one\r\ntwo\r\nthree")
  (check-true (flow-lens-can? plain-lens 'put))
  (check-false (flow-lens-can? plain-lens 'put-marks)))
