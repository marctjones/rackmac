#lang racket/base
;; The commonmark package's xexprs written in cmark's HTML layout (tests/oracle-test.rkt). Takes
;; the xml library's `cdata?`/`cdata-string` as arguments so requiring this module does not need
;; the package.
(require racket/string (only-in "../html.rkt" escape-href))
(provide xexprs->spec-html)

(define (escape s)
  (let* ([s (string-replace s "&" "&amp;")] [s (string-replace s "<" "&lt;")]
         [s (string-replace s ">" "&gt;")] [s (string-replace s "\"" "&quot;")])
    s))

;; The package's xexprs in cmark's HTML layout (what our renderer and the spec examples use):
;; block tags on their own lines, `<br />` followed by a newline, tight items' paragraph
;; content inline after `<li>`, destinations escaped as cmark's houdini_escape_href does.
(define (xexprs->spec-html xs cdata? cdata-string)
  (define out (open-output-string))
  (define last-char #\newline)
  (define (emit s) (unless (string=? s "") (write-string s out) (set! last-char (string-ref s (sub1 (string-length s))))))
  (define (cr) (unless (eqv? last-char #\newline) (emit "\n")))
  (define (attrs x) (if (and (pair? (cdr x)) (list? (cadr x)) (or (null? (cadr x)) (pair? (car (cadr x))))) (cadr x) '()))
  (define (kids x) (if (and (pair? (cdr x)) (list? (cadr x)) (or (null? (cadr x)) (pair? (car (cadr x))))) (cddr x) (cdr x)))
  (define (attr x k) (let ([a (assq k (attrs x))]) (and a (cadr a))))
  (define (block? x) (and (pair? x) (memq (car x) '(p h1 h2 h3 h4 h5 h6 hr pre blockquote ul ol li))))
  (define (node x)
    (cond
      [(string? x) (emit (escape x))]
      [(cdata? x) (emit (cdata-string x))]
      [(pair? x)
       (define tag (car x))
       (case tag
         [(p h1 h2 h3 h4 h5 h6)
          (cr) (emit (format "<~a>" tag)) (for-each node (kids x)) (emit (format "</~a>\n" tag))]
         [(hr) (cr) (emit "<hr />\n")]
         [(pre)
          (define code (car (kids x)))
          (define cls (attr code 'class))
          (cr) (emit (if cls (format "<pre><code class=\"~a\">" (escape cls)) "<pre><code>"))
          (for-each node (kids code)) (emit "</code></pre>\n")]
         [(blockquote) (cr) (emit "<blockquote>\n") (for-each node (kids x)) (cr) (emit "</blockquote>\n")]
         [(ul ol)
          (define start (attr x 'start))
          (cr) (emit (if start (format "<~a start=\"~a\">\n" tag start) (format "<~a>\n" tag)))
          (for-each node (kids x)) (emit (format "</~a>\n" tag))]
         [(li)
          ;; a tight item's paragraph content is spliced in, so a cdata child is an HTML block
          ;; only when no inline content stands next to it
          (define ks (list->vector (kids x)))
          (define (inline-at? i) (and (< -1 i (vector-length ks)) (not (block? (vector-ref ks i)))
                                      (not (html-block-at? i))))
          (define (html-block-at? i)
            (and (cdata? (vector-ref ks i))
                 (not (and (> i 0) (let ([p (vector-ref ks (sub1 i))]) (not (or (block? p) (cdata? p))))))
                 (not (and (< (add1 i) (vector-length ks))
                           (let ([n (vector-ref ks (add1 i))]) (not (or (block? n) (cdata? n))))))))
          (cr) (emit "<li>")
          (for ([k (in-vector ks)] [i (in-naturals)])
            (define blk? (or (block? k) (html-block-at? i)))
            (when blk? (cr))
            (node k)
            (when (and blk? (cdata? k)) (cr)))
          (emit "</li>\n")]
         [(br) (emit "<br />\n")]
         [(a)
          (emit (format "<a href=\"~a\"" (escape-href (attr x 'href))))
          (when (attr x 'title) (emit (format " title=\"~a\"" (escape (attr x 'title)))))
          (emit ">") (for-each node (kids x)) (emit "</a>")]
         [(img)
          (emit (format "<img src=\"~a\" alt=\"~a\"" (escape-href (attr x 'src)) (escape (attr x 'alt))))
          (when (attr x 'title) (emit (format " title=\"~a\"" (escape (attr x 'title)))))
          (emit " />")]
         [else (emit (format "<~a>" tag)) (for-each node (kids x)) (emit (format "</~a>" tag))])]
      [else (void)]))
  (for ([x (in-list xs)])
    (node x)
    (when (cdata? x) (cr)))
  (get-output-string out))

