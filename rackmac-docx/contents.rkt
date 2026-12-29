#lang racket/base
;; A table of contents put in, brought up to date and taken out (docs/WORD-PROCESSOR.md), in the document itself: a TOC field with a paragraph for each heading, a link
;; to it in each, as Word makes it. Nothing here knows on which page a heading is. So an entry shows a number only when Word had written one for its heading, and
;; the field is marked for Word to do it again when it opens the file.
(require racket/contract/base racket/list racket/string
         "looks.rkt" "model.rkt" "numbering.rkt" "references.rkt" "revisions.rkt" "text.rkt" "xml.rkt" (submod "ops.rkt" internals) (only-in "ops.rkt" call-with-id-source))
(provide (contract-out
          ;; In front of the paragraph that this place of the text is in.
          [with-contents (->* (docx? exact-nonnegative-integer?) ((integer-in 1 9)) docx?)]      ; and how many levels of headings are in it
          ;; -> the document, how many were changed, and how many are in a part of the document that is only shown
          [with-contents-updated (-> docx? (values docx? exact-nonnegative-integer? exact-nonnegative-integer?))]
          [without-contents (-> docx? docx?)]))

(define (cannot why) (raise-user-error why))
(define (item name value) (x name (list (cons 'w:val value)) '()))
;; How wide the lines of the document are, in twentieths of a point.
(define (line-width d)
  (define section (for/last ([b (in-list (docx-body d))] #:when (and (x? b) (eq? (x-name b) 'w:sectPr))) b))
  (define (of name attribute) (let ([e (and section (x-kid section name))]) (and e (string->number (x-attr e attribute "")))))
  (define-values (page left right) (values (of 'w:pgSz 'w:w) (of 'w:pgMar 'w:left) (of 'w:pgMar 'w:right)))
  (if (and page left right (> (- page left right) 1000)) (inexact->exact (round (- page left right))) 9016))
(define (its-styles d)
  (define width (number->string (line-width d)))
  (for/list ([level (in-range 1 10)])
    (list (format "toc ~a" level)
          (x 'w:style (list '(w:type . "paragraph") (cons 'w:styleId (format "TOC~a" level)))
             (list (item 'w:name (format "toc ~a" level))
                   (x 'w:pPr '() (list (x 'w:tabs '() (list (x 'w:tab (list '(w:val . "right") '(w:leader . "dot") (cons 'w:pos width)) '())))
                                       (x 'w:spacing '((w:after . "100")) '())
                                       (x 'w:ind (list (cons 'w:left (number->string (* 220 (sub1 level))))) '()))))))))

;; ---- the headings -----------------------------------------------------------------------------------

;; id, level from 1, number or #f, words.
(struct heading (id level number words))
(define (headings d lowest highest)
  (define labels (docx-numbering-labels d))
  (define t (docx->text d))
  (define levels
    (for*/hash ([s (in-list (word-text-settings t))] #:when (eq? (third s) 'word-outline) [i (in-range (first s) (second s))]
                [id (in-value (for/or ([p (in-list (word-text-settings t))]) (and (eq? (third p) 'word-paragraph) (<= (first p) i (sub1 (second p))) (fourth p))))] #:when id)
      (values id (fourth s))))
  (for*/list ([p (in-list (all-paragraphs (accept-all (docx-body d))))]
              [level (in-value (hash-ref levels (para-id p) #f))] #:when (and level (<= lowest level highest))
              [words (in-value (string-normalize-spaces (para-text p)))] #:unless (string=? words ""))
    (define l (hash-ref labels (para-id p) #f))
    (heading (para-id p) level (and l (not (label-unsupported? l)) (regexp-match? #px"[[:alnum:]]" (label-text l)) (label-text l)) words)))

;; ---- one table ---------------------------------------------------------------------------------------

;; -> the document with a bookmark round each heading, and the paragraphs. look: level -> the w:pPr of an entry. page: the name of a bookmark -> the number that Word
;; had written, or #f.
(define (entries d code its look page)
  (define-values (marked names)
    (for/fold ([d d] [names '()] #:result (values d (reverse names))) ([h (in-list its)])
      (define-values (next name) (with-bookmark d (heading-id h) "_Toc"))
      (values next (cons name names))))
  (define (mark type . more) (run '() #f (list (x 'w:fldChar (cons (cons 'w:fldCharType type) more) '()))))
  (define opening (list (mark "begin" '(w:dirty . "true")) (run '() #f (list (x 'w:instrText '((xml:space . "preserve")) (list (string-append " " code " "))))) (mark "separate")))
  (define used (used-paragraph-ids d))
  (define lines
    (for/list ([h (in-list its)] [name (in-list names)] [i (in-naturals 1)])
      (define number (page name))
      (define words
        (append (if (heading-number h) (list (run '() #f (list (mk-t (heading-number h)) (x 'w:tab '() '())))) '())
                (list (run '() #f (list (mk-t (heading-words h)))))
                (if number (cons (run '() #f (list (x 'w:tab '() '()))) (field-runs (string-append "PAGEREF " name " \\h") number #f)) '())))
      (define-values (id paraId) (fresh-paragraph-id d used))
      (para id (if paraId (list (cons 'w14:paraId paraId)) '()) (with-number-stop (look (heading-level h)) h)
            (append (if (= i 1) opening '())
                    (list (wrap 'w:hyperlink (list (cons 'w:anchor name) '(w:history . "1")) words))
                    (if (= i (length its)) (list (mark "end")) '())))))
  (values marked lines))
;; Between a number and the words is a tab, which needs a place of its own to go to: the next one is the page's, at the other side.
(define (with-number-stop ppr h)
  (define tabs (x-kid ppr 'w:tabs))
  (define (left? t) (member (x-attr t 'w:val) '("left" "start" "num")))
  (cond
    [(or (not (heading-number h)) (and tabs (ormap left? (x-elements tabs)))) ppr]
    [else
     (define at (+ (* 220 (sub1 (heading-level h))) (max 440 (* 110 (+ 2 (string-length (heading-number h)))))))
     (define stop (x 'w:tab (list '(w:val . "left") (cons 'w:pos (number->string at))) '()))
     (define kids (x-kids ppr))
     (struct-copy x ppr
                  [kids (cond [tabs (for/list ([k (in-list kids)]) (if (eq? k tabs) (struct-copy x tabs [kids (cons stop (x-kids tabs))]) k))]
                              ;; the order that the file format wants
                              [else (define-values (before after) (splitf-at kids (lambda (k) (not (and (x? k) (memq (x-name k) after-tabs))))))
                                    (append before (list (x 'w:tabs '() (list stop))) after)])])]))
(define after-tabs
  '(w:suppressAutoHyphens w:kinsoku w:wordWrap w:overflowPunct w:topLinePunct w:autoSpaceDE w:autoSpaceDN w:bidi w:adjustRightInd w:snapToGrid w:spacing w:ind w:contextualSpacing
    w:mirrorIndents w:suppressOverlap w:jc w:textDirection w:textAlignment w:textboxTightWrap w:outlineLvl w:divId w:cnfStyle w:rPr w:sectPr w:pPrChange))
(define ((plain-look ids) level) (x 'w:pPr '() (list (item 'w:pStyle (list-ref ids (sub1 level))))))

(define (with-contents d0 at [depth 3])
  (call-with-id-source d0
    (lambda ()
      (define place (place-in d0 at))
      (define its (headings d0 1 depth))
      (when (null? its) (cannot (if (null? (headings d0 1 9)) "There are no headings in this document yet. Make a paragraph a heading first." "The headings of this document are all of deeper levels. Choose more levels.")))
      (unless (findf (lambda (b) (and (para? b) (equal? (para-id b) (car place)))) (docx-body d0)) (cannot "A table of contents cannot be put in a table."))
      (define-values (d ids) (with-named-styles d0 (take (its-styles d0) depth)))
      (define-values (marked lines) (entries d (format "TOC \\o \"1-~a\" \\h \\z \\u" depth) its (plain-look ids) (lambda (_name) #f)))
      (docx-with-body marked (append* (for/list ([b (in-list (docx-body marked))]) (if (and (para? b) (equal? (para-id b) (car place))) (append lines (list b)) (list b))))))))

;; ---- those that are there -----------------------------------------------------------------------------

;; from, to: which of the body's blocks. whole?: whether there is nothing in them but it.
(struct table (from to code whole?))
;; Whether these blocks can be replaced or taken out: paragraphs of entries alone, without the end of a section, a bookmark, a comment, a picture or a tracked change.
(define (only-entries? blocks)
  (define (entry-words? k)
    (cond [(run? k) (for/and ([i (in-list (run-items k))]) (or (string? i) (and (memq (x-name i) '(w:t w:tab w:fldChar w:instrText w:lastRenderedPageBreak)) #t)))]
          [(wrap? k) (and (eq? (wrap-name k) 'w:hyperlink) (andmap entry-words? (wrap-kids k)))]
          [(x? k) (and (memq (x-name k) '(w:proofErr)) #t)]
          [else #f]))
  (for/and ([b (in-list blocks)])
    (and (para? b) (not (and (para-ppr b) (or (x-kid (para-ppr b) 'w:sectPr) (x-kid (para-ppr b) 'w:pPrChange) (para-mark-revision b)))) (andmap entry-words? (para-kids b)))))
(define (blocks-of d t) (take (drop (docx-body d) (table-from t)) (add1 (- (table-to t) (table-from t)))))
;; The levels that the field asks for, (list lowest highest), when what it says is all known here; another switch chooses other paragraphs.
(define (levels-of code)
  (define m (regexp-match #px"^(?i:TOC)((?:\\s+(?:\\\\o\\s+\"[1-9]-[1-9]\"|\\\\[hzu]))+)\\s*$" code))
  (define range (and m (regexp-match #px"\\\\o\\s+\"([1-9])-([1-9])\"" (second m))))
  (and range (map string->number (rest range))))
(define (items-of p)
  (let walk ([kids (para-kids p)])
    (append* (for/list ([k (in-list kids)])
               (cond [(run? k) (filter x? (run-items k))] [(rev? k) (walk (rev-kids k))] [(wrap? k) (walk (wrap-kids k))] [else '()])))))
(define (tables d)
  (define-values (found _open _depth)
    (for/fold ([found '()] [open #f] [depth 0] #:result (values (reverse found) open depth)) ([b (in-list (docx-body d))] [i (in-naturals)])
      (cond
        [(para? b)
         ;; open: (list from code nothing-before?) while one goes on, code a list of its pieces
         (for/fold ([found found] [open open] [depth depth]) ([e (in-list (items-of b))] [n (in-naturals)])
           (define type (and (eq? (x-name e) 'w:fldChar) (x-attr e 'w:fldCharType)))
           (cond
             [(equal? type "begin") (values found (if (zero? depth) (list i '() (zero? n)) open) (add1 depth))]
             [(and (eq? (x-name e) 'w:instrText) (= depth 1)) (values found (list (first open) (cons (x-text e) (second open)) (third open)) depth)]
             [(equal? type "end")
              (define code (if (= depth 1) (string-trim (string-append* (reverse (second open)))) ""))
              (values (if (regexp-match? #px"^(?i:TOC)\\b" code)
                          (cons (table (first open) i code (and (third open) (= n (sub1 (length (items-of b)))))) found)
                          found)
                      (if (= depth 1) #f open) (max 0 (sub1 depth)))]
             [else (values found open depth)]))]
        [else (values found open depth)])))
  found)
(define (inside-other-parts d)
  (define (contents-in e) (if (x? e) (+ (if (and (eq? (x-name e) 'w:instrText) (regexp-match? #px"^\\s*(?i:TOC)\\b" (x-text e))) 1 0) (for/sum ([k (in-list (x-kids e))]) (contents-in k))) 0))
  (for/sum ([b (in-list (docx-body d))] #:unless (para? b)) (contents-in (block->x b))))

(define (with-contents-updated d0)
  (call-with-id-source d0
    (lambda ()
      (define all (tables d0))
      (for/fold ([d d0] [changed 0] [left (inside-other-parts d0)]) ([t (in-list (reverse all))])     ; from the last, so that the places of the others stay
        (define (stay) (values d changed (add1 left)))
        (define levels (levels-of (table-code t)))
        (define its (if levels (headings d (first levels) (second levels)) '()))
        (define old (blocks-of d t))
        (cond
          [(or (not (table-whole? t)) (null? its) (not (only-entries? old))) (stay)]
          [else
           (define-values (pages said) (pages-in old))
           (define-values (styled ids) (with-named-styles d (its-styles d)))
           (define plain (plain-look ids))
           (define (look level)
             (or (for/or ([p (in-list old)]) (and (para-ppr p) (equal? (x-attr (or (x-kid (para-ppr p) 'w:pStyle) (x 'none '() '())) 'w:val) (list-ref ids (sub1 level)))
                                                  (para-ppr p)))
                 (plain level)))
           (define now (for/list ([h (in-list its)]) (string-normalize-spaces (string-append (or (heading-number h) "") " " (heading-words h)))))
           (cond
             [(equal? now said) (values d changed left)]
             [else
              (define-values (marked lines) (entries styled (table-code t) its look (lambda (name) (hash-ref pages name #f))))
              (define body (docx-body marked))
              (values (docx-with-body marked (append (take body (table-from t)) lines (drop body (add1 (table-to t))))) (add1 changed) left)])])))))

;; Of the paragraphs of a table: the name of a heading's bookmark -> its page; and what each entry says without that.
(define (pages-in lines)
  (define-values (pages said)
    (for/fold ([pages (hash)] [said '()]) ([p (in-list lines)])
      (define-values (words code number _state)
        (for/fold ([words '()] [code ""] [number '()] [state '()]) ([e (in-list (items-of p))])
          (define type (and (eq? (x-name e) 'w:fldChar) (x-attr e 'w:fldCharType)))
          (define in-page? (regexp-match? #rx"PAGEREF" code))
          (cond
            [(equal? type "begin") (values words "" number (cons 'code state))]
            [(equal? type "separate") (values words code number (if (pair? state) (cons 'result (rest state)) state))]
            [(equal? type "end") (values words (if in-page? "done" code) (if in-page? (list (string-append* (reverse number)) code) number) (if (pair? state) (rest state) state))]
            [(eq? (x-name e) 'w:instrText) (values words (string-append code (x-text e)) number state)]
            [(eq? (x-name e) 'w:tab) (values (cons " " words) code number state)]
            [(eq? (x-name e) 'w:t) (if in-page? (values words code (cons (x-text e) number) state) (values (cons (x-text e) words) code number state))]
            [else (values words code number state)])))
      (define name (and (= (length number) 2) (regexp-match #px"PAGEREF\\s+(\\S+)" (second number))))
      (values (if name (hash-set pages (second name) (first number)) pages)
              (cons (string-normalize-spaces (string-append* (reverse words))) said))))
  (values pages (filter (lambda (s) (not (string=? s ""))) (reverse said))))

(define (without-contents d)
  (define all (tables d))
  (cond
    [(null? all) (cannot (if (zero? (inside-other-parts d)) "There is no table of contents in this document." "This table of contents was made in Word, and can only be taken out there."))]
    [(or (pair? (rest all)) (not (table-whole? (first all))) (not (only-entries? (blocks-of d (first all))))) (cannot "This table of contents can only be taken out in Word.")]
    [else (docx-with-body d (append (take (docx-body d) (table-from (first all))) (drop (docx-body d) (add1 (table-to (first all))))))]))
