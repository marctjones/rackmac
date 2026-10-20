#lang racket/base
;; A document "modulo positions" (design §5, mdlib-serialize #327): the tree as an s-expression
;; without spans, tokens, segments or the source text, with what the serializer normalizes on
;; purpose left out -- setext versus ATX, fenced versus indented code and the fence character,
;; bullet characters and ordered delimiters, where reference definitions stand (apart from
;; the tree, each normalized label with its first definition, which is what links resolve
;; to) -- and adjacent text nodes merged. Two
;; documents with equal skeletons render the same and index the same.
(require racket/list racket/string "../main.rkt" "../inlines.rkt" "../refs.rkt")
(provide document-skeleton)

(define (document-skeleton doc)
  (define source (document-text doc))
  (define defs '())
  (define (line-text l) (string-append (make-string (third l) #\space) (substring source (first l) (second l))))
  (define (blk b)
    (cond
      [(paragraph? b) (list 'p (cell (paragraph-inlines b)))]
      [(heading? b) (list 'h (heading-level b) (heading-keyword b) (cell (heading-inlines b)))]
      [(thematic-break? b) '(hr)]
      [(code-block? b)
       (list 'code (let ([i (code-block-info b)]) (and i (> (string-length i) 0) i))
             (map line-text (code-block-lines b)))]
      [(html-block? b) (list 'html (html-block-kind b) (map line-text (html-block-lines b)))]
      [(link-ref-def? b)
       (set! defs (cons (list (link-ref-def-label b) (link-ref-def-dest b) (link-ref-def-title b)) defs))
       #f]
      [(block-quote? b) (cons 'quote (blks (block-quote-children b)))]
      [(list-block? b)
       (list* 'list (list-block-ordered? b) (and (list-block-ordered? b) (list-block-start-number b))
              (list-block-tight? b)
              (for/list ([i (in-list (list-block-children b))])
                (list* 'item (list-item-task i) (blks (list-item-children i)))))]
      [(table? b)
       (list 'table (table-alignments b)
             (for/list ([c (in-list (table-head b))]) (cell (table-cell-inlines c)))
             (for/list ([r (in-list (table-rows b))]) (for/list ([c (in-list r)]) (cell (table-cell-inlines c)))))]
      [(front-matter? b) (list 'front-matter (front-matter-fields b))]
      [else (list 'unknown b)]))
  (define (blks bs) (filter values (map blk bs)))
  (define tree (blks (document-children doc)))
  (define refmap ; normalized label -> first (dest title)
    (for/fold ([h (hash)]) ([d (in-list (reverse defs))])
      (define k (normalize-label (first d)))
      (if (hash-has-key? h k) h (hash-set h k (cdr d)))))
  (list tree (sort (hash->list refmap) string<? #:key car)))

(define (cell c) (inls (cell-relative-inlines c) (inline-cell-content c)))

(define (inls xs content)
  ;; merge adjacent text nodes
  (let loop ([xs (map (lambda (x) (inl x content)) xs)] [acc '()])
    (cond
      [(null? xs) (reverse acc)]
      [(and (pair? acc) (eq? (car (car xs)) 'text) (eq? (car (car acc)) 'text))
       (loop (cdr xs) (cons (list 'text (string-append (cadr (car acc)) (cadr (car xs)))) (cdr acc)))]
      [else (loop (cdr xs) (cons (car xs) acc))])))

(define (inl x content)
  (define (slice) (substring content (inline-start x) (inline-end x)))
  (cond
    [(text? x) (list 'text (text-value x))]
    [(soft-break? x) '(soft)]
    [(hard-break? x) '(hard)]
    [(emph? x) (cons 'emph (inls (emph-children x) content))]
    [(strong? x) (cons 'strong (inls (strong-children x) content))]
    [(strike? x) (cons 'strike (inls (strike-children x) content))]
    [(code-span? x) (list 'code (code-span-value x))]
    [(link? x) (list 'link (link-kind x) (link-dest x) (link-title x) (link-label x) (inls (link-children x) content))]
    [(image? x) (list 'image (image-kind x) (image-dest x) (image-title x) (image-label x) (inls (image-children x) content))]
    [(raw-html? x) (list 'raw-html (slice))]
    [(wiki-link? x) (list 'wiki (wiki-link-target x) (wiki-link-heading x) (wiki-link-alias x))]
    [(tag? x) (list 'tag (tag-name x))]
    [(date-ref? x) (list 'date (date-ref-date x) (date-ref-keyword x))]
    [(state-keyword? x) (list 'keyword (state-keyword-keyword x))]
    [else (list 'unknown x)]))
