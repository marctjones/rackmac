#lang racket/base
;; Headers and footers read and changed as words (docs/WORD-EDITOR.md). All of one is a single string, as it is asked for in one line: "{line}" stands between two
;; paragraphs, "{cell}" where a cell of a table ends, "{tab}" for a tab, "{page}" and "{pages}" for the number of the page and of all pages, and any other
;; name for something that can be kept or taken out, but not put in, such as "{picture}". Only what is different is written, so the formatting of the rest stays.
;; A section that has none of its own has the one of the section before (sections.rkt).
(require racket/contract/base racket/list racket/string
         "diff.rkt" "looks.rkt" "model.rkt" "package.rkt" "references.rkt" "sections.rkt" "text.rkt" "xml.rkt" (submod "ops.rkt" internals) (only-in "ops.rkt" call-with-id-source))
(define kind/c (or/c 'header 'footer))
(define type/c (or/c 'default 'first 'even))
(provide (contract-out
          ;; type: which pages it is on: the first one of its section, the even ones, or all others. here?: whether its section says it itself. words: as above.
          [struct story ([kind kind/c] [type type/c] [here? boolean?] [words string?])]
          ;; Of each section those that show, and whether its first page has its own.
          [docx-stories (-> docx? (listof (cons/c boolean? (listof story?))))]
          [docx-even-pages? (-> docx? boolean?)]         ; whether even pages have their own
          ;; Where a section has none yet, all sections before it have none either, and they get it too.
          [with-story (-> docx? exact-nonnegative-integer? kind/c type/c string? docx?)]
          [with-first-page (-> docx? exact-nonnegative-integer? boolean? docx?)]
          ;; The section gets copies of the headers and footers that it has from the one before, to be changed by themselves.
          [with-own-stories (-> docx? exact-nonnegative-integer? docx?)]
          ;; "Page 1 of 3" in the middle of the footer.
          [with-page-numbers (-> docx? exact-nonnegative-integer? docx?)]))
(struct story (kind type here? words) #:transparent)

(define (cannot why) (raise-user-error why))
(define (item name value) (x name (list (cons 'w:val value)) '()))
(define (key-of kind type) (cons (if (eq? kind 'header) 'w:headerReference 'w:footerReference) (symbol->string type)))

;; ---- which there are ------------------------------------------------------------------------------------

(define (on? e) (and e (not (member (x-attr e 'w:val) '("0" "false" "off")))))
(define (docx-even-pages? d)
  (define r (findf (lambda (r) (string-suffix? (or (rel-type r) "") "/settings")) (part-rels (docx-pkg d) (docx-main d))))
  (define xd (and r (package-xdoc (docx-pkg d) (resolve-target (docx-main d) (rel-target r)))))
  (and xd (on? (x-kid (xdoc-root xd) 'w:evenAndOddHeaders))))
(define (types-of d e) (append (if (on? (x-kid e 'w:titlePg)) '(first) '()) '(default) (if (docx-even-pages? d) '(even) '())))

(define (part-named d id)
  (define r (findf (lambda (r) (equal? (rel-id r) id)) (part-rels (docx-pkg d) (docx-main d))))
  (define name (and r (resolve-target (docx-main d) (rel-target r))))
  (and name (package-ref (docx-pkg d) name) name))

(define (docx-stories d)
  (define elements (section-elements d))
  (define read (make-hash))
  (define (words-of id)
    (hash-ref! read id (lambda () (let ([name (part-named d id)]) (and name (words-in (lines-in d (blocks-of d name))))))))
  (for/list ([e (in-list elements)] [references (in-list (references-in-effect elements))])
    (define own (own-references e))
    (cons (on? (x-kid e 'w:titlePg))
          (for*/list ([kind (in-list '(header footer))] [type (in-list (types-of d e))]
                      [id (in-value (hash-ref references (key-of kind type) #f))] #:when id
                      [words (in-value (words-of id))] #:when words)
            (story kind type (hash-has-key? own (key-of kind type)) words)))))

;; ---- as lines ---------------------------------------------------------------------------------------------

;; Page numbers that Word put there itself stand in a control that names the gallery they are from. They are read, and written when the header is changed, without it.
(define (blocks-of d name)
  (define (from-gallery? k) (and (x? k) (eq? (x-name k) 'w:sdt) (let ([p (x-kid k 'w:sdtPr)]) (and p (x-kid p 'w:docPartObj) #t))))
  (define (opened kids) (append* (for/list ([k (in-list kids)]) (if (from-gallery? k) (opened (let ([c (x-kid k 'w:sdtContent)]) (if c (x-kids c) '()))) (list k)))))
  (read-story-blocks (opened (x-kids (xdoc-root (package-xdoc (docx-pkg d) name)))) (string-append name ":")))

;; what: a letter, or the name of what stands there. from, to: where it is in its paragraph.
(struct token (what from to) #:transparent)
;; id: the paragraph, or #f for one that cannot be changed. in-cell?: whether it is the last one of a cell.
(struct story-line (id tokens in-cell?) #:transparent)

(define (lines-in d blocks)
  (define t (if (null? (filter (lambda (b) (or (para? b) (tbl? b))) blocks)) #f (docx->text (docx-with-body d blocks))))
  (define s (if t (word-text-string t) ""))
  (define said (make-hasheqv))
  (define ranges (make-hasheqv))        ; where a field begins -> its instruction and its end
  (when t
    (for ([p (in-list (word-text-settings t))])
      (when (eq? (third p) 'word-field) (hash-set! ranges (first p) (cons (fourth p) (second p))))
      (when (memq (third p) '(word-paragraph word-break word-object ends))
        (for ([i (in-range (first p) (second p))]) (hash-update! said i (lambda (h) (hash-set h (third p) (fourth p))) (hasheq))))))
  (define (at i key) (hash-ref (hash-ref said i (hasheq)) key #f))
  (let loop ([i 0] [from 0] [tokens '()] [lines '()])
    (define (one! what to) (loop to from (cons (token what (- i from) (- to from)) tokens) lines))
    (cond
      [(>= i (string-length s)) (reverse lines)]
      [(hash-ref ranges i #f) => (lambda (field) (one! (field-name (car field)) (cdr field)))]
      [else
       (define c (string-ref s i))
       (cond
         [(char=? c #\tab) (one! 'tab (add1 i))]
         [(eq? (at i 'word-break) 'line) (one! 'break (add1 i))]
         [(char=? c #\uFFFC) (one! (if (eq? (first (at i 'word-object)) 'image) 'picture 'object) (add1 i))]
         [(char=? c #\page) (one! 'break (add1 i))]
         [(not (char=? c #\newline)) (one! c (add1 i))]
         ;; those of rows and of the table itself are no paragraphs
         [(memq (at i 'ends) '(row table)) (loop (add1 i) (add1 i) '() lines)]
         [else (loop (add1 i) (add1 i) '() (cons (story-line (at i 'word-paragraph) (reverse tokens) (eq? (at i 'ends) 'cell)) lines))])])))
(define (field-name code)
  (define its (string-downcase (car (append (string-split code) '("field")))))
  (cond [(string=? its "numpages") 'pages] [(regexp-match? #px"^[a-z]+$" its) (string->symbol its)] [else 'field]))

(define (name-of what) (if (char? what) (string what) (format "{~a}" what)))
(define (words-in lines)
  (define all (append* (for/list ([l (in-list lines)]) (append (map token-what (story-line-tokens l)) (list (if (story-line-in-cell? l) 'cell 'line))))))
  (string->immutable-string (string-append* (map name-of (if (and (pair? all) (eq? (last all) 'line)) (drop-right all 1) all)))))

;; What was typed, as lines of letters and names, in groups that a "{cell}" ends each but the last one. known: names that mean something here.
(define (typed-groups words known)
  (define clean (regexp-replace* #px"[\u0000-\u001f\uFFFC]" words " "))
  (define its
    (append* (for/list ([piece (in-list (regexp-match* #px"[{][a-z]+[}]|[^{]+|[{]" clean))])
               (define name (and (regexp-match? #px"^[{][a-z]+[}]$" piece) (string->symbol (substring piece 1 (sub1 (string-length piece))))))
               (if (memq name known) (list name) (string->list piece)))))
  (map (lambda (group) (parted group 'line)) (parted its 'cell)))
(define (parted l at)
  (let loop ([l l])
    (define-values (one others) (splitf-at l (lambda (o) (not (eq? o at)))))
    (if (null? others) (list one) (cons one (loop (rest others))))))

;; ---- changed --------------------------------------------------------------------------------------------------

(define (same-start as bs) (for/sum ([a (in-list as)] [b (in-list bs)] #:break (not (equal? a b))) 1))
(define (same-ends as bs)
  (define start (same-start as bs))
  (values start (same-start (reverse (drop as start)) (reverse (drop bs start)))))

(define can-be-put-in '(tab page pages))
;; old: its tokens, new: letters and names.
(define (with-tokens p old new)
  (define hunks (hunks-between old new))
  (when (and (pair? hunks) (let tracked? ([ks (para-kids p)]) (for/or ([k (in-list ks)]) (or (rev? k) (and (wrap? k) (tracked? (wrap-kids k)))))))
    (cannot "There are tracked changes in this line. It can only be changed in Word."))
  ;; from the last to the first, so that the places before stay right
  (struct-copy para p [kids (for/fold ([kids (para-kids p)]) ([h (in-list hunks)]) (apply with-hunk kids h))]))
;; (list from to put-in) each, the last one first: the place in the paragraph that goes, and what comes there.
(define (hunks-between old new)
  (define-values (as bs) (values (list->vector old) (list->vector new)))
  (define end (if (null? old) 0 (token-to (last old))))
  (define (place i) (if (< i (vector-length as)) (token-from (vector-ref as i)) end))
  (define script
    (or (diff (map token-what old) new)
        (append (for/list ([i (in-range (vector-length as))]) (list 'delete i)) (for/list ([j (in-range (vector-length bs))]) (list 'insert j)))))
  (define-values (done open _next)      ; open: from to and what is put in, the last one first
    (for/fold ([done '()] [open #f] [i 0]) ([o (in-list script)])
      (define now (or open (list (place i) (place i) '())))
      (case (first o)
        [(equal) (values (if open (cons open done) done) #f (add1 i))]
        [(delete) (values done (list (first now) (token-to (vector-ref as i)) (third now)) (add1 i))]
        [else (values done (list (first now) (second now) (cons (vector-ref bs (second o)) (third now))) i)])))
  (if open (cons open done) done))
(define (with-hunk kids a b put-in)
  (for ([w (in-list put-in)] #:when (and (symbol? w) (not (memq w can-be-put-in))))
    (cannot (format "~a can be kept or taken out here, and not put in or moved." (name-of w))))
  (define without (if (= a b) kids (delete-in-kids kids '() a b (covered-fields kids a b))))
  ;; letters that stand together, and each field by itself; from the last to the first, as all of them go to the same place
  (define pieces
    (for/fold ([pieces '()] #:result (reverse pieces)) ([w (in-list put-in)])
      (define letter (cond [(char? w) (string w)] [(eq? w 'tab) "\t"] [else #f]))
      (cond [(not letter) (cons w pieces)]
            [(and (pair? pieces) (string? (first pieces))) (cons (string-append letter (first pieces)) (rest pieces))]
            [else (cons letter pieces)])))
  (for/fold ([kids without]) ([piece (in-list pieces)])
    (cond
      [(string? piece) (insert-into-kids kids a (text->items piece))]
      [else
       (define-values (left right _split?) (cut-kids kids '() a))
       (define beside (or (deep-last-run left) (deep-first-run right)))
       (append left (field-runs (if (eq? piece 'page) "PAGE" "NUMPAGES") "1" (and beside (strip-rpr-change (run-rpr beside)))) right)])))

(define (with-lines d blocks words #:align [align #f])
  (define lines (lines-in d blocks))
  (define known (append '(line cell) can-be-put-in (filter symbol? (append-map (lambda (l) (map token-what (story-line-tokens l))) lines))))
  (define groups
    (let loop ([lines lines])
      (define-values (these others) (splitf-at lines (lambda (l) (not (story-line-in-cell? l)))))
      (if (null? others) (list these) (cons (append these (list (first others))) (loop (rest others))))))
  (define new (typed-groups words known))
  (unless (= (length new) (length groups)) (cannot "This has a table in it. Every {cell} has to stay."))
  (define-values (changes gone added)      ; id -> its new tokens; ids; (cons id lines), what comes after a paragraph
    (for/fold ([changes (hash)] [gone '()] [added '()]) ([old (in-list groups)] [new (in-list new)] #:unless (equal? (map (lambda (l) (map token-what (story-line-tokens l))) old) (if (null? old) '() new)))
      (define (says l) (map token-what (story-line-tokens l)))
      (define-values (start end) (same-ends (map says old) new))
      ;; there is always one left for what is new to stand beside
      (define-values (from to) (if (and (pair? old) (= (length old) (+ start end))) (if (positive? start) (values (sub1 start) end) (values start (sub1 end))) (values start end)))
      (define-values (was is) (values (drop-right (drop old from) to) (drop-right (drop new from) to)))
      (for ([l (in-list was)]) (unless (story-line-id l) (cannot "This line can only be changed in Word.")))
      (cond
        [(null? old) (if (equal? new '(())) (values changes gone added) (values changes gone (cons (cons #f new) added)))]
        [else
         (define both (min (length was) (length is)))
         (values (for/fold ([h changes]) ([l (in-list was)] [tokens (in-list is)]) (hash-set h (story-line-id l) (cons (story-line-tokens l) tokens)))
                 (append (map story-line-id (drop was both)) gone)
                 (if (> (length is) both) (cons (cons (story-line-id (list-ref was (sub1 both))) (drop is both)) added) added))])))
  (define (new-line like tokens) (with-tokens (para #f '() (and like (copied-ppr (para-ppr like))) '()) '() tokens))
  (define changed
    (map-paragraphs
     (lambda (p)
       (define change (hash-ref changes (para-id p) #f))
       (define after (assoc (para-id p) added))
       (cond [(member (para-id p) gone) '()]
             [else (cons (if change (with-tokens p (car change) (cdr change)) p) (map (lambda (tokens) (new-line p tokens)) (if after (cdr after) '())))]))
     blocks))
  (define below (assoc #f added))
  (append changed (if below (map (lambda (tokens) (new-line #f tokens)) (cdr below)) '())))

(define (story-style kind)
  (define name (symbol->string kind))
  (list name (x 'w:style (list '(w:type . "paragraph") (cons 'w:styleId (string-titlecase name)))
                (list (item 'w:name name)
                      (x 'w:pPr '() (list (x 'w:tabs '() (list (x 'w:tab '((w:val . "center") (w:pos . "4680")) '()) (x 'w:tab '((w:val . "right") (w:pos . "9360")) '())))
                                          (x 'w:spacing '((w:after . "0") (w:line . "240") (w:lineRule . "auto")) '())))))))
(define (type-of-part kind) (format "application/vnd.openxmlformats-officedocument.wordprocessingml.~a+xml" kind))
(define (relationship-of kind) (format "http://schemas.openxmlformats.org/officeDocument/2006/relationships/~a" kind))
(define (free-name d kind)
  (define folder (cadr (regexp-match #rx"^(.*/|)[^/]*$" (docx-main d))))
  (for*/first ([n (in-naturals 1)] [name (in-value (format "~a~a~a.xml" folder kind n))] #:unless (package-ref (docx-pkg d) name)) name))
(define (with-reference-to d section kind type id)
  (define key (key-of kind type))
  (with-section-elements d
    (for/list ([e (in-list (section-elements d))] [n (in-naturals)])
      (if (= n section) (with-section-child e (x (car key) (list (cons 'w:type (cdr key)) (cons 'r:id id)) '())) e))))

(define (part-in-effect d section kind type)
  (define id (hash-ref (list-ref (references-in-effect (section-elements d)) section) (key-of kind type) #f))
  (and id (part-named d id)))
(define (with-story d0 section kind type words)
  (call-with-id-source d0
    (lambda ()
      (define there (part-in-effect d0 section kind type))
      (define-values (d name)
        (cond
          [there (values d0 there)]
          [else
           (define-values (d ids) (with-named-styles d0 (list (story-style kind))))
           (define name (free-name d kind))
           (define root (x (if (eq? kind 'header) 'w:hdr 'w:ftr) (list (cons 'xmlns:w wml-ns)) (list (x 'w:p '() (list (x 'w:pPr '() (list (item 'w:pStyle (first ids)))))))))
           (define-values (pk id) (package-with-new-part (docx-pkg d) (docx-main d) name (new-xdoc root) (relationship-of kind) (type-of-part kind)))
           (values (with-reference-to (struct-copy docx d [pkg pk]) 0 kind type id) name)]))
      (define blocks (blocks-of d name))
      (define new (with-lines d blocks words))
      (if (and there (equal? new blocks)) d0 (with-content d name new)))))
(define (with-content d name blocks)
  (define xd (package-xdoc (docx-pkg d) name))
  (struct-copy docx d [pkg (package-set (docx-pkg d) name (struct-copy xdoc xd [root (struct-copy x (xdoc-root xd) [kids (blocks->x blocks)])]))]))

(define (with-first-page d section on)
  (with-section-elements d
    (for/list ([e (in-list (section-elements d))] [n (in-naturals)])
      (cond [(not (= n section)) e] [on (with-section-child e (x 'w:titlePg '() '()))] [else (without-section-children e '(w:titlePg))]))))

(define (with-own-stories d section)
  (define elements (section-elements d))
  (define own (own-references (list-ref elements section)))
  (define from-before (for/list ([(k id) (in-hash (list-ref (references-in-effect elements) section))] #:unless (hash-has-key? own k)) (cons k id)))
  (when (null? from-before) (cannot "This section shares no header or footer with the one before."))
  (for/fold ([d d]) ([r (in-list from-before)])
    (define kind (if (eq? (caar r) 'w:headerReference) 'header 'footer))
    (define name (part-named d (cdr r)))
    (cond
      [(not name) d]
      [else
       (define new (free-name d kind))
       (define its-rels (package-ref (docx-pkg d) (rels-name name)))
       (define-values (pk id) (package-with-new-part (docx-pkg d) (docx-main d) new (package-xdoc (docx-pkg d) name) (relationship-of kind) (type-of-part kind)))
       (with-reference-to (struct-copy docx d [pkg (if its-rels (package-set pk (rels-name new) its-rels) pk)]) section kind (string->symbol (cdar r)) id)])))

(define page-of-pages "Page {page} of {pages}")
(define (with-page-numbers d section)
  (define (words-of d type)
    (define name (part-in-effect d section 'footer type))
    (and name (words-in (lines-in d (blocks-of d name)))))
  (define without (filter (lambda (type) (not (regexp-match? #rx"{page}" (or (words-of d type) "")))) (if (docx-even-pages? d) '(default even) '(default))))
  (when (null? without) (cannot "The footer has page numbers already."))
  (for/fold ([d d]) ([type (in-list without)])
    (define words (or (words-of d type) ""))
    (define new (with-story d section 'footer type (cond [(regexp-match? #rx"(^|{line})$" words) (string-append words page-of-pages)] [else (string-append words "{line}" page-of-pages)])))
    (define name (part-in-effect new section 'footer type))
    (define blocks (blocks-of new name))
    (define its (last (filter para? blocks)))
    (with-content new name (replace-paragraphs blocks (hash (para-id its) (lambda (p) (struct-copy para p [ppr (set-ppr-property (para-ppr p) 'w:jc "center")])))))))
