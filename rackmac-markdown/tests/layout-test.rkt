#lang racket/base
;; Layout for the PDF renderer (mdlib-layout #401): line boxes never leave the measure, a hard
;; break always starts a new line, table columns are as wide as their widest cell and capped
;; at the measure, images scale to the measure, code lines are one row however they wrap, list
;; markers hang in the indent -- over the spec examples, the extension corpus, the fixtures
;; and generated documents with a fixed-width fake measurer (layout asks the dc for nothing
;; but `get-text-extent`), and over the fixtures once with a real bitmap-dc%, headless.
(require json racket/class racket/draw racket/file racket/list racket/path racket/runtime-path rackunit
         "../main.rkt" "../layout.rkt" "ext-corpus.rkt" "doc-gen.rkt")

(define-runtime-path spec-path "spec/spec-0.31.2.json")
(define-runtime-path fixtures "fixtures")

;; --- a fake measurer: every character half its font's size wide ----------------------------

(define (size-of base) (case base [(heading-1) 24] [(heading-2) 20] [(heading-3) 17] [(heading-4) 15]
                         [(heading-5) 13] [(heading-6) 12] [(code) 11] [else 12]))
(define (fake-font base bold? italic?) (list base bold? italic?))
(define fake-dc
  (new (class object%
         (define/public (get-text-extent s font [combine? #f] [offset 0])
           (define size (size-of (car font)))
           (values (* (string-length s) size 1/2) (* size 6/5) (* size 1/4) 0))
         (super-new))))

(define (layout md width #:extensions [ext all-extensions] #:image-size [image-size (lambda (d) #f)])
  (layout-document (parse-document md #:extensions ext) fake-dc #:width width #:fonts fake-font
                   #:image-size image-size))

;; --- the invariants ---------------------------------------------------------------------------

(define eps 1e-6)
(define (item-left it) (cond [(glyph? it) (glyph-x it)] [(picture? it) (picture-x it)]
                             [(rule? it) (min (rule-x0 it) (rule-x1 it))] [(checkbox? it) (checkbox-x it)]))
(define (item-right it) (cond [(glyph? it) (+ (glyph-x it) (glyph-width it))] [(picture? it) (+ (picture-x it) (picture-width it))]
                              [(rule? it) (max (rule-x0 it) (rule-x1 it))] [(checkbox? it) (+ (checkbox-x it) (checkbox-size it))]))
(define (marker? it) (or (checkbox? it) (and (glyph? it) (memq 'marker (glyph-roles it)))))

;; Every box inside the measure; every item inside its box, a marker inside the measure.
(define (check-within boxes width name)
  (for ([b (in-list boxes)])
    (with-check-info (['document name] ['box (lbox-kind b)])
      (check-true (>= (lbox-x b) (- eps)))
      (check-true (<= (+ (lbox-x b) (lbox-width b)) (+ width eps)))
      (for* ([r (in-list (lbox-rows b))] [it (in-list (lrow-items r))])
        (if (marker? it)
            (check-true (>= (+ (lbox-x b) (item-left it)) (- eps)) "a marker stays in the measure")
            (check-true (>= (item-left it) (- eps)) (format "~s starts inside its box" it)))
        (check-true (<= (item-right it) (+ (lbox-width b) eps)) (format "~s ends inside its box" it))))))

;; After every hard break, the next glyph opens a row.
(define (check-hard-breaks doc boxes name)
  (define (breaks xs)
    (append* (for/list ([x (in-list xs)])
               (cond [(hard-break? x) (list x)]
                     [(emph? x) (breaks (emph-children x))] [(strong? x) (breaks (strong-children x))]
                     [(strike? x) (breaks (strike-children x))] [(link? x) (breaks (link-children x))]
                     [else '()]))))
  (for ([b (in-list boxes)] #:when (memq (lbox-kind b) '(paragraph heading)) #:when (leaf-block? (lbox-node b)))
    (define rows (for/list ([r (in-list (lbox-rows b))])
                   (sort (filter (lambda (it) (and (glyph? it) (not (marker? it)))) (lrow-items r)) < #:key glyph-x)))
    (for ([hb (in-list (breaks (block-inlines (lbox-node b))))])
      (define after (for*/first ([r (in-list rows)] [g (in-list r)] #:when (>= (glyph-node-start g) (inline-end hb))) g))
      (when after
        (with-check-info (['document name] ['glyph after])
          (check-true (for/or ([r (in-list rows)]) (and (pair? r) (eq? (car r) after)))
                      "the glyph after a hard break opens a row"))))))

(define (check-document name md width)
  (define doc (parse-document md #:extensions all-extensions))
  (define boxes (layout-document doc fake-dc #:width width #:fonts fake-font))
  (check-within boxes width name)
  (check-hard-breaks doc boxes name))

(test-case "line boxes stay in the measure; hard breaks start lines (every corpus, fake measurer)"
  (for ([e (in-list (call-with-input-file spec-path read-json))])
    (check-document (format "example ~a" (hash-ref e 'example)) (hash-ref e 'markdown) 120))
  (for ([c (in-list ext-corpus)] [k (in-naturals)]) (check-document (format "corpus ~a" k) c 150))
  (for ([f (in-list (directory-list fixtures #:build? #t))] #:when (regexp-match? #rx"[.]md$" (path->string f)))
    (check-document (path->string f) (file->string f) 300))
  (for ([seed (in-range 1 301)]) (check-document (format "seed ~a" seed) (generate-document seed) 200)))

;; --- particular cases -------------------------------------------------------------------------

(define (grid-xs box) ; a table's vertical rules, left to right
  (sort (remove-duplicates (for*/list ([it (in-list (lrow-items (car (lbox-rows box))))]
                                       #:when (and (rule? it) (= (rule-x0 it) (rule-x1 it))))
                             (rule-x0 it)))
        <))

(test-case "table columns: the widest cell's width, capped at the measure"
  (define md "| a | bbbbbb |\n|---|---|\n| ccc | d |\n")
  (define pad (layout-style-cell-padding default-layout-style))
  (define wide (car (layout md 1000)))
  (check-equal? (lbox-kind wide) 'table)
  ;; 6 pt per character at 12 pt: column 1 holds "ccc" (18), column 2 "bbbbbb" (36)
  (check-equal? (grid-xs wide) (list 0.0 (+ 18.0 (* 2 pad)) (+ 18.0 36.0 (* 4 pad))))
  (define narrow (car (layout md 40)))
  (check-true (<= (last (grid-xs narrow)) (+ 40 eps)) "never wider than the measure")
  (define (col-widths b) (let ([xs (grid-xs b)]) (for/list ([a xs] [b (cdr xs)]) (- b a))))
  (define ws (col-widths wide)) (define ns (col-widths narrow))
  (check-= (/ (first ns) (second ns)) (/ (first ws) (second ws)) 1e-9 "scaled down together")
  (check-equal? (length (lbox-rows wide)) 2 "one row per table row"))

(test-case "images scale to the measure; one without a size prints its description"
  (define sized (lambda (dest) (and (equal? dest "big.png") '(1000 . 500))))
  (define p (for*/first ([r (in-list (lbox-rows (car (layout "![a](big.png)" 300 #:image-size sized))))]
                         [it (in-list (lrow-items r))] #:when (picture? it))
              it))
  (check-equal? (list (picture-width p) (picture-height p)) '(300.0 150.0))
  (define alt (layout "![the *alt* text](none.png)" 300 #:image-size sized))
  (check-equal? (for*/list ([r (lbox-rows (car alt))] [it (lrow-items r)]) (glyph-text it)) '("the" "alt" "text"))
  (check-true (for*/and ([r (lbox-rows (car alt))] [it (lrow-items r)]) (caddr (glyph-font it))) "in italics"))

(test-case "a code line wraps within its row; rows are source lines"
  (define code (car (layout (string-append "```\n" (make-string 100 #\x) "\nshort\n```\n") 200)))
  (check-equal? (lbox-kind code) 'code)
  (check-equal? (length (lbox-rows code)) 2)
  (check-true (> (length (lrow-items (car (lbox-rows code)))) 1) "the long line wraps")
  (check-equal? (apply string-append (map glyph-text (lrow-items (car (lbox-rows code))))) (make-string 100 #\x))
  (check-equal? (map glyph-text (lrow-items (cadr (lbox-rows code)))) '("short")))

(test-case "markers hang in the indent; a nested first item carries both"
  (define (markers b) (filter marker? (lrow-items (car (lbox-rows b)))))
  (define bullets (layout "- a\n- b\n" 300))
  (check-equal? (length bullets) 2)
  (check-true (for/and ([b bullets]) (= 1 (length (markers b)))))
  (check-true (for/and ([b bullets]) (< (item-left (car (markers b))) 0)))
  (check-equal? (map glyph-text (markers (car (layout "3. x\n" 300)))) '("3."))
  (check-true (checkbox? (car (markers (car (layout "- [x] done\n" 300))))))
  (check-equal? (checkbox-state (car (markers (car (layout "- [x] done\n" 300))))) 'done)
  (define nested (car (layout "- - a\n" 300)))
  (check-equal? (length (markers nested)) 2)
  (check-true (apply < (map item-left (markers nested))) "the outer marker further out")
  (check-equal? (length (layout "-\n" 300)) 1 "an empty item still shows its marker"))

(test-case "quotes indent and carry a bar; spacing comes from kind"
  (define st default-layout-style)
  (define q (car (layout "> > deep\n" 300)))
  (check-= (lbox-x q) (* 2 (layout-style-quote-indent st)) eps)
  (check-equal? (length (lbox-decorations q)) 2)
  (define h (car (layout "# Title\n" 300)))
  (check-equal? (list (lbox-space-before h) (lbox-space-after h))
                (list (layout-style-heading-before st) (layout-style-heading-after st)))
  (check-true (> (lrow-height (car (lbox-rows h))) (lrow-height (car (lbox-rows (car (layout "body\n" 300)))))))
  (check-equal? (length (layout "<div>x</div>\n\n[r]: /u\n" 300)) 0 "HTML and definitions do not print"))

;; --- a real dc ----------------------------------------------------------------------------------

(define (real-font base bold? italic?)
  (make-font #:size (size-of base) #:family (if (eq? base 'code) 'modern 'roman)
             #:weight (if (or bold? (memq base '(heading-1 heading-2 heading-3 heading-4 heading-5 heading-6))) 'bold 'normal)
             #:style (if italic? 'italic 'normal)))

(test-case "every fixture lays out on a bitmap-dc%, headless"
  (define dc (new bitmap-dc% [bitmap (make-bitmap 1 1)]))
  (for ([f (in-list (directory-list fixtures #:build? #t))] #:when (regexp-match? #rx"[.]md$" (path->string f)))
    (define doc (parse-document (file->string f) #:extensions all-extensions))
    (define t0 (current-process-milliseconds))
    (define boxes (layout-document doc dc #:width 468 #:fonts real-font))
    (printf "layout-test: ~a, ~a boxes in ~a ms CPU\n" (path->string (file-name-from-path f)) (length boxes)
            (- (current-process-milliseconds) t0))
    (check-true (> (length boxes) 100))
    (check-within boxes 468 (path->string f))
    (check-hard-breaks doc boxes (path->string f))))
