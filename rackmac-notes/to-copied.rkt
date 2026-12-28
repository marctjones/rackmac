#lang racket/base
;; A stretch of a note as HTML, for the clipboard: Word, Outlook and other programs show it with its headings, lists, tables and letters, and not with Markdown's marks
;; (rackmac #963). It is not the page that document->html makes of a whole note: it starts and ends inside blocks, and says everything in what those programs read.
(require racket/contract/base racket/list racket/string
         (prefix-in md: "../rackmac-markdown/main.rkt") (only-in "../rackmac-markdown/headings.rkt" inlines->text) (only-in "../rackmac-markdown/entities.rkt" unescape-string) "../rackmac-markdown/footnotes.rkt")
(provide
 (contract-out
  ;; Where nothing would show, as of front matter alone, the text itself.
  [copied-html (-> md:document? exact-nonnegative-integer? exact-nonnegative-integer? string?)]))

(define (escaped s) (regexp-replaces s '([#rx"&" "\\&amp;"] [#rx"<" "\\&lt;"] [#rx">" "\\&gt;"] [#rx"\"" "\\&quot;"])))
(define (tagged tag content #:with [attributes ""]) (if (string=? content "") "" (format "<~a~a>~a</~a>" tag attributes content tag)))

(define (copied-html doc from to)
  (define source (md:document-text doc))
  (define (touched? start end) (and (< start to) (> end from)))
  (define (block-touched? b) (touched? (md:block-start b) (md:block-end b)))
  (define (touched blocks) (filter block-touched? blocks))
  (define (whole? start end) (<= from start end to))
  ;; What of the source between these two places is in the stretch.
  (define (written start end) (let ([a (max start from)] [b (min end to)]) (if (< a b) (substring source a b) "")))

  ;; ---- in a line
  (define notes (document-footnotes doc))
  (define (begins-note? i) (and (md:footnote-ref? i) (footnote-start? notes i)))
  (define (inlines is)
    (string-append*
     (for/list ([i (in-list is)] [before (in-list (cons #f is))] [after (in-list (append (if (pair? is) (rest is) '()) '(#f)))])
       (cond [(and (md:text? i) before (begins-note? before)) (inline (without-colon i))]
             [(and (md:soft-break? i) after (begins-note? after)) (if (touched? (md:inline-start i) (md:inline-end i)) "<br>" "")]       ; each on a line of its own
             [else (inline i)]))))
  (define (without-colon i) (md:text (add1 (md:inline-start i)) (md:inline-end i) (md:inline-tokens i) (substring (md:text-value i) 1)))
  (define (inline i)
    (define-values (start end) (values (md:inline-start i) (md:inline-end i)))
    (define (words value) (escaped (if (whole? start end) value (written start end))))
    (cond
      [(not (touched? start end)) ""]
      [(md:text? i) (if (whole? start end) (escaped (md:text-value i)) (escaped (part-of i)))]
      [(md:soft-break? i) " "]
      [(md:hard-break? i) "<br>"]
      [(md:strong? i) (tagged "b" (inlines (md:strong-children i)))]
      [(md:emph? i) (tagged "i" (inlines (md:emph-children i)))]
      [(md:strike? i) (tagged "s" (inlines (md:strike-children i)))]
      [(md:code-span? i)
       (define ticks (string-length (first (regexp-match #rx"^`*" source start end))))
       (tagged "code" (escaped (if (whole? (+ start ticks) (- end ticks)) (md:code-span-value i) (written (+ start ticks) (- end ticks)))))]
      [(md:link? i)
       (define content (if (null? (md:link-children i)) (escaped (md:link-dest i)) (inlines (md:link-children i))))
       ;; a link to another note or file leads nowhere from there
       (if (regexp-match? #px"^(?i:https?://|mailto:)" (md:link-dest i)) (tagged "a" content #:with (format " href=\"~a\"" (escaped (md:link-dest i)))) content)]
      [(md:wiki-link? i)
       (define shown (caar (regexp-match-positions #px"[^|]*$" source (+ start 2) (- end 2))))      ; what follows the bar, or all of it
       (escaped (written shown (- end 2)))]
      [(md:image? i) (escaped (inlines->text (md:image-children i)))]
      [(md:state-keyword? i) (tagged "b" (words (md:state-keyword-keyword i)))]
      [(md:footnote-ref? i) (let ([its (footnote-of notes i)]) (if its (format "<sup>~a</sup>" (footnote-number its)) (escaped (written start end))))]
      [(md:raw-html? i)
       (define its (substring source start end))
       (cond [(regexp-match? #px"^<(?i:br)\\s*/?>$" its) "<br>"] [(regexp-match? #rx"^<!--" its) ""] [else (escaped (written start end))])]
      [else (escaped (written start end))]))       ; a tag, a date

  ;; Of words that are there in part: without the backslash before a sign, and with the character that &amp; stands for.
  (define (part-of i)
    (let next ([at (md:inline-start i)] [tokens (md:inline-tokens i)])
      (cond
        [(null? tokens) (written at (md:inline-end i))]
        [else
         (define-values (start end) (values (md:token-start (first tokens)) (md:token-end (first tokens))))
         (string-append (written at start)
                        (if (and (eq? (md:token-role (first tokens)) 'entity) (touched? start end)) (unescape-string (substring source start end)) "")
                        (next end (rest tokens)))])))

  ;; ---- blocks
  (define (code-lines lines)
    (string-join (for/list ([l (in-list lines)] #:when (or (touched? (first l) (second l)) (< from (first l) to)))
                   (string-append (if (<= from (first l)) (make-string (third l) #\space) "") (string-trim (written (first l) (second l)) "\r" #:left? #f)))
                 "\n"))
  (define (blocks bs) (string-append* (map block (touched bs))))
  (define (block b [bare? #f])          ; bare?: a paragraph of a list without room between its items
    (cond
      [(md:paragraph? b) (let ([its (inlines (md:block-inlines b))]) (if bare? its (tagged "p" its)))]
      [(md:heading? b) (tagged (format "h~a" (md:heading-level b)) (inlines (md:block-inlines b)))]
      [(md:thematic-break? b) "<hr>"]
      [(md:code-block? b) (tagged "pre" (escaped (code-lines (md:code-block-lines b))))]
      [(md:html-block? b) (let ([its (code-lines (md:html-block-lines b))]) (if (regexp-match? #px"^\\s*<!--" (written-whole b)) "" (tagged "pre" (escaped its))))]
      [(md:block-quote? b) (tagged "blockquote" (blocks (md:block-quote-children b)))]
      [(md:list-block? b) (list-of b)]
      [(md:table? b) (table-of b)]
      [else ""]))                       ; front matter, and where a link by a label leads
  (define (written-whole b) (substring source (md:block-start b) (md:block-end b)))
  (define (list-of b)
    (define items (touched (md:list-block-children b)))
    (define (children-of item) (md:list-item-children item))
    (cond
      [(null? items) ""]
      ;; it is all further in than this list
      [(and (null? (rest items)) (pair? (children-of (first items))) (not (block-touched? (first (children-of (first items)))))) (blocks (children-of (first items)))]
      [else
       (define number (and (md:list-block-ordered? b) (+ (md:list-block-start-number b) (index-of (md:list-block-children b) (first items) eq?))))
       (tagged (if number "ol" "ul")
               (string-append* (for/list ([i (in-list items)])
                                 (define box (case (md:list-item-task i) [(#f) ""] [(done) "\u2611 "] [(cancelled) "\u2612 "] [(in-progress) "\u25EA "] [else "\u2610 "]))
                                 (define its (string-append* (map (lambda (c) (block c (md:list-block-tight? b))) (touched (children-of i)))))
                                 ;; the box is in the first paragraph, not above it
                                 (define boxed (if (string-prefix? its "<p>") (string-append "<p>" box (substring its 3)) (string-append box its)))
                                 (format "<li>~a</li>" boxed)))
               #:with (if (and number (not (= number 1))) (format " start=\"~a\"" number) ""))]))
  ;; The cells between the first and the last that are in it are there whole, so that each is in its column.
  (define (table-of b)
    (define (row cells tag)
      (if (ormap block-touched? cells)
          (tagged "tr" (string-append* (for/list ([c (in-list cells)] [align (in-list (md:table-alignments b))])
                                         (format "<~a style=\"border:1px solid #999;padding:3px 6px~a\">~a</~a>" tag (if align (format ";text-align:~a" align) "") (inlines (md:block-inlines c)) tag))))
          ""))
    (tagged "table" (string-append (row (md:table-head b) "th") (string-append* (map (lambda (cells) (row cells "td")) (md:table-rows b))))
            #:with " style=\"border-collapse:collapse\""))

  ;; ---- all of it
  ;; The words of one paragraph, item or cell, which go into the middle of a line there. A heading that is there whole stays one.
  ;; Spaces at the ends of a line are in no block.
  (define first-place (let on ([i from]) (if (and (< i to) (char=? (string-ref source i) #\space)) (on (add1 i)) i)))
  (define last-place (let back ([i to]) (if (and (> i first-place) (char=? (string-ref source (sub1 i)) #\space)) (back (sub1 i)) i)))
  (define line
    (let within ([bs (md:document-children doc)])
      (for/or ([b (in-list bs)] #:when (<= (md:block-start b) first-place last-place (md:block-end b)))
        (cond
          [(or (md:paragraph? b) (md:table-cell? b)) b]
          [(md:heading? b) (let ([its (md:block-inlines b)]) (and (pair? its) (not (whole? (md:inline-start (first its)) (md:inline-end (last its)))) b))]
          [(md:block-quote? b) (within (md:block-quote-children b))]
          [(md:list-block? b) (within (md:list-block-children b))]
          [(md:list-item? b) (within (md:list-item-children b))]
          [(md:table? b) (within (append* (md:table-head b) (md:table-rows b)))]
          [else #f]))))
  (define made
    (if line
        ;; its spaces at the ends count
        (as-they-are (inlines (md:block-inlines line)))
        (blocks (md:document-children doc))))
  (string-append "<meta charset=\"utf-8\">" (if (string=? made "") (as-they-are (escaped (substring source from to))) made)))
(define (as-they-are content) (tagged "span" content #:with " style=\"white-space:pre-wrap\""))
