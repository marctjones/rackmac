#lang racket/base
;; Markdown into the flowing-text model (rackmac#733's get half; rackmac#741 reads slides with it).
;; Markdown is source-first (owner decision D2): the note's text is what is saved, so this is a get
;; only, for import, export, conversion and the slide reader. What the model cannot show (raw HTML,
;; an HTML block) goes in the losses, so a view can say so.
;;
;;   (markdown->flow-view text)                 the whole note: blocks, and front matter as metadata
;;   (markdown-blocks->flow blocks text next!)  some of a parsed note's blocks, ids from next!
;;                                              seen: is told the id of each block with words, item or picture, and what it was made of
(require racket/list racket/string racket/contract/base
         (prefix-in md: "ast.rkt") (only-in "main.rkt" parse-document block-inlines)
         "../rackmac-flow/main.rkt")

(provide
 (contract-out
  [markdown->flow-view (->* (string?) (#:extensions md:extension-set?) flow-view?)]
  [markdown-blocks->flow (->* ((listof md:block?) string? (-> node-id?)) (#:seen (-> node-id? md:block? any))
                              (values (listof block?) (listof flow-loss?)))]
  [markdown-inlines->flow (-> (listof md:inline?) string? (values (listof inline?) (listof flow-loss?)))]))

(define (markdown->flow-view text #:extensions [exts md:all-extensions])
  (define doc (parse-document text #:extensions exts))
  (define n 0)
  (define (next!) (begin0 n (set! n (add1 n))))
  (define-values (blocks losses) (markdown-blocks->flow (md:document-children doc) text next!))
  (define fm (findf md:front-matter? (md:document-children doc)))
  (define meta (for/hasheq ([f (in-list (or (and fm (md:front-matter-fields fm)) '()))]
                            #:when (string? (car f)))
                 (values (string->symbol (car f)) (cdr f))))
  (flow-view (make-flow-doc blocks #:meta meta) losses))

;; ---- inlines ----------------------------------------------------------------------------------------

(define (inlines-of b) (block-inlines b))

(define (markdown-inlines->flow is text)
  (define losses '())
  (define (lose! what detail) (set! losses (cons (flow-loss #f what detail) losses)))
  (define (src x) (substring text (md:inline-start x) (md:inline-end x)))
  (define (walk is marks)
    (append*
     (for/list ([x (in-list is)])
       (cond
         [(md:text? x) (list (run (md:text-value x) marks))]
         [(md:soft-break? x) (list (run " " marks))]
         [(md:hard-break? x) (list (atom 'break #f "\n" marks))]
         [(md:emph? x) (walk (md:emph-children x) (hash-set marks 'italic #t))]
         [(md:strong? x) (walk (md:strong-children x) (hash-set marks 'bold #t))]
         [(md:strike? x) (walk (md:strike-children x) (hash-set marks 'strike #t))]
         [(md:code-span? x) (list (run (md:code-span-value x) (hash-set marks 'code #t)))]
         [(md:link? x)
          (if (null? (md:link-children x))
              (list (run (md:link-dest x) (hash-set marks 'link (md:link-dest x))))
              (walk (md:link-children x) (hash-set marks 'link (md:link-dest x))))]
         [(md:image? x)
          (list (atom 'image (md:image-dest x) (plain (md:image-children x)) marks))]
         [(md:wiki-link? x)
          (list (run (or (md:wiki-link-alias x) (if (string=? (md:wiki-link-target x) "") (md:wiki-link-heading x) (md:wiki-link-target x)))
                     (hash-set marks 'link (string-append "wiki:" (md:wiki-link-target x)))))]
         [(md:tag? x) (list (run (string-append "#" (md:tag-name x)) (hash-set marks 'tag (md:tag-name x))))]
         [(md:raw-html? x) (lose! 'raw-html (format "Inline HTML is not shown: ~a" (src x))) '()]
         [else (list (run (src x) marks))]))))
  (values (normalize-inlines (walk is no-marks)) (reverse losses)))

(define (plain is)
  (string-append* (for/list ([x (in-list is)])
                    (cond [(md:text? x) (md:text-value x)]
                          [(md:emph? x) (plain (md:emph-children x))]
                          [(md:strong? x) (plain (md:strong-children x))]
                          [(md:code-span? x) (md:code-span-value x)]
                          [else ""]))))

;; ---- blocks -----------------------------------------------------------------------------------------

(define (lines-text text lines)
  (string-join (for/list ([l (in-list lines)])
                 (string-append (make-string (caddr l) #\space) (substring text (car l) (cadr l))))
               "\n"))

;; A paragraph that is only an image is an image block.
(define (lone-image b)
  (define is (filter (lambda (x) (not (md:soft-break? x))) (inlines-of b)))
  (and (= (length is) 1) (md:image? (car is)) (car is)))

(define (markdown-blocks->flow blocks text next! #:seen [seen void])
  (define losses '())
  (define (lose! loss) (set! losses (cons loss losses)))
  (define (content b)
    (define-values (c ls) (markdown-inlines->flow (inlines-of b) text))
    (for-each lose! ls)
    c)
  (define (of! b) (let ([id (next!)]) (seen id b) id))
  (define (convert b level)
    (cond
      [(md:heading? b) (list (para (of! b) (hasheq) (string->symbol (format "heading-~a" (md:heading-level b))) (content b)))]
      [(and (md:paragraph? b) (lone-image b))
       => (lambda (im) (list (image (of! b) (hasheq) (md:image-dest im) (plain (md:image-children im)) (or (md:image-title im) ""))))]
      [(md:paragraph? b) (list (para (of! b) (hasheq) 'body (content b)))]
      [(md:code-block? b)
       (define t (lines-text text (md:code-block-lines b)))
       (list (code (of! b) (hasheq) (or (md:code-block-info b) "") (if (string=? t "") '() (list (run t no-marks)))))]
      [(md:thematic-break? b) (list (island (next!) (hasheq) 'thematic-break "A horizontal rule." #f))]
      [(md:html-block? b)
       (define id (next!))
       (lose! (flow-loss id 'html-block "An HTML block is kept but not shown."))
       (list (island id (hasheq) 'html "HTML" (lines-text text (md:html-block-lines b))))]
      [(md:block-quote? b)
       (list (blockquote (next!) (hasheq) (append-map (lambda (c) (convert c level)) (md:block-quote-children b))))]
      [(md:list-block? b)
       (append*
        (for/list ([it (in-list (md:list-block-children b))])
          (define kids (md:list-item-children it))
          (define first-leaf (and (pair? kids) (or (md:paragraph? (car kids)) (md:heading? (car kids))) (car kids)))
          (define item-block
            (item (of! it) (hasheq) 'body (if (md:list-block-ordered? b) 'ordered 'bullet) level
                  (md:list-item-task it) (if first-leaf (content first-leaf) '())))
          (cons item-block
                (append-map (lambda (c) (convert c (add1 level)))
                            (if first-leaf (cdr kids) kids)))))]
      [(md:table? b)
       (define (cell* c) (cell (next!) (hasheq) 1 1 (list (para (of! c) (hasheq) 'body (content c)))))
       (define (row* cs) (row (next!) (hasheq) (map cell* cs)))
       (list (table (next!) (hasheq 'alignments (md:table-alignments b) 'header-rows 1)
                    (cons (row* (md:table-head b)) (map row* (md:table-rows b)))))]
      [else '()]))   ; front matter (read as metadata), link reference definitions
  (define out (append-map (lambda (b) (convert b 0)) blocks))
  (values out (reverse losses)))

(module+ test
  (require rackunit)
  (define v (markdown->flow-view "---\ntitle: Q4\n---\n# Plan\n\nSome **bold** and *it* with [a link](http://x.y).\n\n- one\n- two\n  - nested\n\n```racket\n(+ 1 2)\n```\n\n![Chart](chart.png)\n\n<div>x</div>\n"))
  (define d (flow-view-doc v))
  (check-equal? (flow-doc-problems d) '())
  (check-equal? (hash-ref (flow-doc-meta d) 'title) "Q4")
  (check-equal? (flow-outline d) (list (list 0 1 "Plan")))
  (check-equal? (flow-text d) "Plan\nSome bold and it with a link.\none\ntwo\nnested\n(+ 1 2)")
  (define p (list-ref (flow-doc-blocks d) 1))
  (check-equal? (para-content p)
                (list (run "Some " no-marks) (run "bold" (hasheq 'bold #t)) (run " and " no-marks)
                      (run "it" (hasheq 'italic #t)) (run " with " no-marks)
                      (run "a link" (hasheq 'link "http://x.y")) (run "." no-marks)))
  (check-equal? (map item-level (filter item? (flow-doc-blocks d))) '(0 0 1))
  (check-true (ormap image? (flow-doc-blocks d)))
  (check-equal? (map flow-loss-what (flow-view-losses v)) '(html-block)))
