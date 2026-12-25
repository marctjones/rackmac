#lang racket/base
;; Headers and footers read and changed as words (docs/WORD-PROCESSOR.md). All of one is a single string, as it is asked for in one line: "{line}" stands between two
;; paragraphs, "{cell}" where a cell of a table ends, "{tab}" for a tab, "{page}" and "{pages}" for the number of the page and of all pages, and any other
;; name for something that can be kept or taken out, but not put in, such as "{picture}". "{sectionpages}" is how many pages the section has. What stands between
;; "{bold}" and "{plain}" is bold. Only what is different is written, so the formatting of the rest stays.
;; A section that has none of its own has the one of the section before (sections.rkt).
(require racket/contract/base racket/list racket/string
         "diff.rkt" "looks.rkt" "model.rkt" (only-in "objects.rkt" text-in) "package.rkt" "pictures.rkt" "references.rkt" (prefix-in only: (only-in "sections.rkt" with-pages without-section-break)) (except-in "sections.rkt" with-pages without-section-break) (only-in "styles.rkt" docx-formatting paragraph-format run-format) "text.rkt" "xml.rkt" (submod "ops.rkt" internals) (only-in "ops.rkt" call-with-id-source))
(define kind/c (or/c 'header 'footer))
(define type/c (or/c 'default 'first 'even))
(provide (contract-out
          ;; type: which pages it is on: the first one of its section, the even ones, or all others. here?: whether its section says it itself. words: as above.
          ;; lines: how it looks, for whoever draws it: of each line what stands at the left, in the middle and at the right, a list each of (cons what bold?). what: words,
          ;; or 'page or 'pages. The cells of a table's row stand beside each other so too.
          [struct story ([kind kind/c] [type type/c] [here? boolean?] [words string?] [lines (listof (list/c list? list? list?))])]
          ;; Of each section those that show, and whether its first page has its own.
          [docx-stories (-> docx? (listof (cons/c boolean? (listof story?))))]
          [docx-even-pages? (-> docx? boolean?)]         ; whether even pages have their own
          ;; Where a section has none yet, all sections before it have none either, and they get it too.
          [with-story (-> docx? exact-nonnegative-integer? kind/c type/c string? docx?)]
          [with-first-page (-> docx? exact-nonnegative-integer? boolean? docx?)]
          ;; The section gets copies of the headers and footers that it has from the one before, to be changed by themselves.
          [with-own-stories (-> docx? exact-nonnegative-integer? docx?)]
          ;; "Page 1 of 3" in the middle of the footer.
          [with-page-numbers (-> docx? exact-nonnegative-integer? docx?)]
          ;; A picture from a file's bytes, such as a logo, before the words, or for the one that stands there. pixels: how wide and high it is. It is not made larger.
          [with-story-picture (-> docx? exact-nonnegative-integer? kind/c type/c bytes? (cons/c exact-positive-integer? exact-positive-integer?) docx?)]
          ;; That picture, the first in the first line: how wide and high it is, in pixels, and what it says of itself, each or #f; #f when there is none. And it with
          ;; another width, in pixels, by which it keeps its shape, or with other words, "" for none.
          [docx-story-picture (-> docx? exact-nonnegative-integer? kind/c type/c (or/c #f (list/c (or/c #f real?) (or/c #f real?) (or/c #f string?))))]
          [with-story-picture-width (-> docx? exact-nonnegative-integer? kind/c type/c (and/c rational? (>/c 0)) docx?)]
          [with-story-picture-description (-> docx? exact-nonnegative-integer? kind/c type/c string? docx?)]
          ;; As sections.rkt has them, and what stands in the middle and at the right of a header or footer goes with the margins.
          [with-pages (-> docx? (listof exact-nonnegative-integer?) (-> page? page?) docx?)]
          [without-section-break (-> docx? exact-nonnegative-integer? docx?)]))
(struct story (kind type here? words lines) #:transparent)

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
    (hash-ref! read id (lambda () (let ([name (part-named d id)]) (and name (cons (words-in (lines-in d (blocks-of d name))) (shown-of d name)))))))
  (for/list ([e (in-list elements)] [references (in-list (references-in-effect elements))])
    (define own (own-references e))
    (cons (on? (x-kid e 'w:titlePg))
          (for*/list ([kind (in-list '(header footer))] [type (in-list (types-of d e))]
                      [id (in-value (hash-ref references (key-of kind type) #f))] #:when id
                      [its (in-value (words-of id))] #:when its)
            (story kind type (hash-has-key? own (key-of kind type)) (car its) (cdr its))))))

;; ---- as lines ---------------------------------------------------------------------------------------------

;; Page numbers that Word put there itself stand in a control that names the gallery they are from. They are read, and written when the header is changed, without it.
(define (blocks-of d name)
  (define (from-gallery? k) (and (x? k) (eq? (x-name k) 'w:sdt) (let ([p (x-kid k 'w:sdtPr)]) (and p (x-kid p 'w:docPartObj) #t))))
  (define (opened kids) (append* (for/list ([k (in-list kids)]) (if (from-gallery? k) (opened (let ([c (x-kid k 'w:sdtContent)]) (if c (x-kids c) '()))) (list k)))))
  (read-story-blocks (opened (x-kids (xdoc-root (package-xdoc (docx-pkg d) name)))) (string-append name ":")))

;; How a header or footer looks. What stands in a frame is where the frame says, and what stands in text boxes, as Word's own page numbers often do, is below
;; the rest. A box may be anywhere on the page, but this is where a person looks for it. `story-words` does not have it, for it cannot be changed there.
(define (shown-of d name)
  (define own (lines-shown (lines-in d (map (lambda (b) (if (para? b) (as-framed b) b)) (blocks-of d name)))))
  (define boxed
    (append* (for/list ([box (in-list (text-boxes (xdoc-root (package-xdoc (docx-pkg d) name))))] [n (in-naturals)])
               (define lines (lines-in d (read-story-blocks (x-kids (cdr box)) (format "~a:box~a:" name n))))
               (lines-shown (for/list ([l (in-list lines)]) (if (and (car box) (not (story-line-ends l))) (struct-copy story-line l [align (car box)]) l))))))
  (define (blank? line) (andmap null? line))
  (if (andmap blank? boxed) own (append (reverse (dropf (reverse own) blank?)) (filter (lambda (l) (not (blank? l))) boxed))))
(define (as-framed p)
  (define ppr (para-ppr p))
  (define frame (and ppr (x-kid ppr 'w:framePr)))
  (define side (and frame (cond [(assoc (x-attr frame 'w:xAlign) '(("center" . "center") ("right" . "right") ("outside" . "right"))) => cdr] [else #f])))
  (if side
      (struct-copy para p [ppr (x (x-name ppr) (x-attrs ppr) (append (filter (lambda (k) (not (and (x? k) (eq? (x-name k) 'w:jc)))) (x-kids ppr)) (list (item 'w:jc side))))])
      p))
;; The text boxes in an element, each once: (cons align w:txbxContent), align being 'center or 'end when the shape is put there, else #f. A shape may be written
;; twice, the second time for programs that do not know the first way.
(define (text-boxes e [align #f])
  (cond
    [(not (x? e)) '()]
    [(eq? (x-name e) 'w:txbxContent) (list (cons align e))]
    [(eq? (x-name e) 'mc:AlternateContent) (let ([ways (x-elements e)]) (if (pair? ways) (text-boxes (first ways) align) '()))]
    [else (define here (or (shape-align e) align)) (append-map (lambda (k) (text-boxes k here)) (x-kids e))]))
(define (shape-align e)
  (define said
    (cond [(eq? (x-name e) 'wp:anchor) (let* ([p (x-kid e 'wp:positionH)] [a (and p (x-kid p 'wp:align))]) (and a (text-in a)))]
          [(regexp-match #px"mso-position-horizontal:\\s*([a-z]+)" (or (x-attr e 'style) "")) => second]
          [else #f]))
  (cond [(assoc said '(("center" . center) ("right" . end) ("outside" . end))) => cdr] [else #f]))

;; what: a letter, or the name of what stands there. from, to: where it is in its paragraph.
;; bold?: #f too for what has no letters. shown: what a field showed last.
(struct token (what from to bold? shown) #:transparent)
(define (has-letters? what) (not (memq what '(tab right break picture object line cell))))
;; 'right: the one tab of a line that has a place at the right alone, as a line without a middle is written. It is "{tab}{tab}" for the person all the same.
(define (tab? what) (memq what '(tab right)))
(define (paired? whats) (let ([after (memq 'tab whats)]) (and after (pair? (rest after)) (eq? (second after) 'tab) (not (memq 'tab (cddr after))))))
(define (with-right whats) (cond [(null? whats) '()] [(eq? (first whats) 'tab) (cons 'right (cddr whats))] [else (cons (first whats) (with-right (rest whats)))]))
(define (as-typed whats) (append-map (lambda (w) (if (eq? w 'right) '(tab tab) (list w))) whats))
;; id: the paragraph, or #f for one that cannot be changed. in-cell?: whether it is the last one of a cell. align: as text.rkt says it. ends: what its break ends in a
;; table; row-ends?: whether its row ends with it.
(struct story-line (id tokens in-cell? align ends row-ends?) #:transparent)

(define (lines-in d blocks)
  (define t (if (null? (filter (lambda (b) (or (para? b) (tbl? b))) blocks)) #f (docx->text (docx-with-body d blocks))))
  (define s (if t (word-text-string t) ""))
  (define said (make-hasheqv))
  (define bold (make-hasheqv))
  (define ranges (make-hasheqv))        ; where a field begins -> its instruction and its end
  (when t
    (for ([p (in-list (word-text-settings t))])
      (when (eq? (third p) 'bold) (for ([i (in-range (first p) (second p))]) (hash-set! bold i #t)))
      (when (eq? (third p) 'word-field) (hash-set! ranges (first p) (cons (fourth p) (second p))))
      (when (memq (third p) '(word-paragraph word-break word-object word-tabs align ends))
        (for ([i (in-range (first p) (second p))]) (hash-update! said i (lambda (h) (hash-set h (third p) (fourth p))) (hasheq))))))
  (define (at i key) (hash-ref (hash-ref said i (hasheq)) key #f))
  (let loop ([i 0] [from 0] [tokens '()] [lines '()])
    (define (one! what to) (loop to from (cons (token what (- i from) (- to from) (and (has-letters? what) (hash-ref bold i #f)) (substring s i to)) tokens) lines))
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
         [(memq (at i 'ends) '(row table))
          (loop (add1 i) (add1 i) '() (if (and (pair? lines) (eq? (at i 'ends) 'row)) (cons (struct-copy story-line (first lines) [row-ends? #t]) (rest lines)) lines))]
         [else (loop (add1 i) (add1 i) '() (cons (story-line (at i 'word-paragraph) (reverse (if (at i 'ends) tokens (right-told tokens (or (at i 'word-tabs) '())))) (eq? (at i 'ends) 'cell) (at i 'align) (at i 'ends) #f) lines))])])))
(define (right-told tokens stops)
  (define tabs (filter (lambda (t) (eq? (token-what t) 'tab)) tokens))
  (if (and (= (length tabs) 1) (equal? (map first stops) '("right")))
      (map (lambda (t) (if (eq? (token-what t) 'tab) (struct-copy token t [what 'right]) t)) tokens)
      tokens))
(define (field-name code)
  (define its (string-downcase (car (append (string-split code) '("field")))))
  (cond [(string=? its "numpages") 'pages] [(regexp-match? #px"^[a-z]+$" its) (string->symbol its)] [else 'field]))

(define (name-of what) (cond [(char? what) (string what)] [(eq? what 'right) "{tab}{tab}"] [else (format "{~a}" what)]))
(define (words-in lines)
  (define end-of-line (lambda (l) (token (if (story-line-in-cell? l) 'cell 'line) 0 0 #f "")))
  (define all (append* (for/list ([l (in-list lines)]) (append (story-line-tokens l) (list (end-of-line l))))))
  (define-values (names _bold?)
    (for/fold ([names '()] [now #f]) ([t (in-list (if (and (pair? all) (eq? (token-what (last all)) 'line)) (drop-right all 1) all))])
      (define turns? (and (has-letters? (token-what t)) (not (eq? now (token-bold? t)))))
      ;; it ends right behind the last bold letter
      (define-values (between before) (splitf-at names (lambda (n) (member n '("{tab}" "{tab}{tab}" "{break}" "{picture}" "{object}" "{line}" "{cell}")))))
      (values (cons (name-of (token-what t)) (cond [(not turns?) names] [now (append between (cons "{plain}" before))] [else (cons "{bold}" names)])) (if turns? (not now) now))))
  (string->immutable-string (string-append* (reverse names))))

;; ---- as they look

;; As the contract of `story` says. A line's first tab goes to the middle and its second to the right, as those of Word's own headers do.
(define (lines-shown lines)
  (cond
    [(null? lines) '()]
    [(story-line-ends (first lines))
     (define-values (row others)
       (let ([before (length (takef lines (lambda (l) (not (story-line-row-ends? l)))))]) (split-at lines (min (length lines) (add1 before)))))
     (append (row-shown row) (lines-shown others))]
    [else (append (map (zones-of (story-line-align (first lines))) (broken (story-line-tokens (first lines)))) (lines-shown (rest lines)))]))
;; At each line break inside a paragraph
(define (broken tokens) (split-by (lambda (t) (eq? (token-what t) 'break)) tokens))
(define (split-by here? tokens)
  (define-values (one others) (splitf-at tokens (lambda (t) (not (here? t)))))
  (if (null? others) (list one) (cons one (split-by here? (rest others)))))
(define ((zones-of align) tokens)
  (define parts (map stretches-shown (split-by (lambda (t) (tab? (token-what t))) tokens)))
  (define right? (ormap (lambda (t) (eq? (token-what t) 'right)) tokens))
  (cond
    [(null? (rest parts)) (case align [(center) (list '() (first parts) '())] [(end) (list '() '() (first parts))] [else (list (first parts) '() '())])]
    [right? (list (first parts) '() (append* (rest parts)))]
    [else (list (first parts) (second parts) (append* (add-between (cddr parts) '((" " . #f)))))]))
(define (row-shown row)
  (define cells
    (let loop ([row row])
      (cond [(null? row) '()]
            [else (define-values (its others) (splitf-at row (lambda (l) (not (story-line-in-cell? l)))))
                  (cons (append* (map (lambda (l) (broken (story-line-tokens l))) (append its (if (pair? others) (list (first others)) '()))))
                        (if (pair? others) (loop (rest others)) '()))])))
  (define high (apply max 0 (map length cells)))
  (for/list ([i (in-range high)])
    (define these (for/list ([c (in-list cells)]) (if (< i (length c)) (stretches-shown (list-ref c i)) '())))
    (cond [(null? (rest these)) ((zones-of (story-line-align (first row))) (let ([c (first cells)]) (list-ref c i)))]
          [else (list (first these) (append* (add-between (filter pair? (drop-right (rest these) 1)) '((" " . #f)))) (last these))])))
;; Letters that stand together and are all bold, or none, are one. A text box or a drawing, which often is only a line or a mark behind the text, is left out.
(define (stretches-shown tokens)
  (define (what-of t)
    (define what (token-what t))
    (cond [(char? what) (string what)] [(eq? what 'page) 'page] [(memq what '(pages sectionpages)) 'pages] [(eq? what 'picture) "[picture]"] [(eq? what 'object) ""]
          [(tab? what) " "] [else (regexp-replace* #px"[[:cntrl:]]+" (token-shown t) " ")]))
  (reverse
   (for/fold ([done '()]) ([t (in-list tokens)])
     (define what (what-of t))
     (define bold? (and (token-bold? t) #t))
     (if (equal? what "") done (if (and (string? what) (pair? done) (string? (car (first done))) (eq? (cdr (first done)) bold?))
         (cons (cons (string->immutable-string (string-append (car (first done)) what)) bold?) (rest done))
         (cons (cons (if (string? what) (string->immutable-string what) what) bold?) done))))))

;; What was typed: (cons what bold?) for each letter and name. known: names that mean something here.
(define (typed-items words known)
  (define clean (regexp-replace* #px"[\u0000-\u001f\uFFFC]" words " "))
  (define-values (items _bold?)
    (for/fold ([items '()] [bold? #f]) ([piece (in-list (regexp-match* #px"[{][a-z]+[}]|[^{]+|[{]" clean))])
      (define name (and (regexp-match? #px"^[{][a-z]+[}]$" piece) (string->symbol (substring piece 1 (sub1 (string-length piece))))))
      (cond [(memq name '(bold plain)) (values items (eq? name 'bold))]
            [else (values (append (reverse (map (lambda (what) (cons what (and bold? (has-letters? what)))) (if (memq name known) (list name) (string->list piece)))) items) bold?)])))
  (reverse items))
;; As lines of letters and names, in groups that a "{cell}" ends each but the last one.
(define (typed-groups words known) (map (lambda (group) (parted group 'line)) (parted (map car (typed-items words known)) 'cell)))
(define (known-in lines) (append '(line cell) can-be-put-in (filter (lambda (w) (and (symbol? w) (not (eq? w 'right)))) (append-map (lambda (l) (map token-what (story-line-tokens l))) lines))))
(define (parted l at #:key [key values])
  (let loop ([l l])
    (define-values (one others) (splitf-at l (lambda (o) (not (eq? (key o) at)))))
    (if (null? others) (list one) (cons one (loop (rest others))))))

;; ---- changed --------------------------------------------------------------------------------------------------

(define (same-start as bs) (for/sum ([a (in-list as)] [b (in-list bs)] #:break (not (equal? a b))) 1))
(define (same-ends as bs)
  (define start (same-start as bs))
  (values start (same-start (reverse (drop as start)) (reverse (drop bs start)))))

(define can-be-put-in '(tab page pages sectionpages))
;; old: its tokens, new: letters and names.
(define (with-tokens p old new)
  (define hunks (hunks-between old new))
  (when (and (pair? hunks) (let tracked? ([ks (para-kids p)]) (for/or ([k (in-list ks)]) (or (rev? k) (and (wrap? k) (tracked? (wrap-kids k)))))))
    (cannot "There are tracked changes in this line. It cannot be changed here."))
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
(define current-counts (make-parameter (hasheq)))      ; 'pages, 'sectionpages -> what is known of how many there are, which shows until a program counts them
(define (taken-out kids from to) (delete-in-kids kids '() from to (covered-fields kids from to)))
(define (with-hunk kids a b put-in)
  (for ([w (in-list put-in)] #:when (and (symbol? w) (not (memq w (cons 'right can-be-put-in)))))
    (cannot (format "~a can be kept or taken out here, and not put in or moved." (name-of w))))
  (define without (if (= a b) kids (taken-out kids a b)))
  ;; letters that stand together, and each field by itself; from the last to the first, as all of them go to the same place
  (define pieces
    (for/fold ([pieces '()] #:result (reverse pieces)) ([w (in-list put-in)])
      (define letter (cond [(char? w) (string w)] [(tab? w) "\t"] [else #f]))
      (cond [(not letter) (cons w pieces)]
            [(and (pair? pieces) (string? (first pieces))) (cons (string-append letter (first pieces)) (rest pieces))]
            [else (cons letter pieces)])))
  (for/fold ([kids without]) ([piece (in-list pieces)])
    (cond
      [(string? piece) (insert-into-kids kids a (text->items piece))]
      [else
       (define-values (left right _split?) (cut-kids kids '() a))
       (define beside (or (deep-last-run left) (deep-first-run right)))
       (append left (field-runs (case piece [(page) "PAGE"] [(pages) "NUMPAGES"] [else "SECTIONPAGES"]) (number->string (hash-ref (current-counts) piece 1)) (and beside (strip-rpr-change (run-rpr beside)))) right)])))

;; width: between the margins of the page that it is on. A line that gets its first tab gets its places for the middle and the right there.
(define (with-lines d blocks words width)
  (define lines (lines-in d blocks))
  (define known (known-in lines))
  (define-values (ours? placed) (placing d))
  ;; new, and like, the paragraph that it was or is like, or #f; old, new: what is in them
  (define (fitted p like old new)
    (if (and (ormap tab? new) (or (not like) (on-its-own? blocks like))
             (or (not like) (not (ormap tab? old)) (ours? like width) (and (memq 'right old) (not (memq 'right new)))))
        (placed p width (or (memq 'right new) (paired? new)))
        p))
  (define (meant old new) (if (and (memq 'right old) (paired? new)) (with-right new) new))
  (define groups
    (let loop ([lines lines])
      (define-values (these others) (splitf-at lines (lambda (l) (not (story-line-in-cell? l)))))
      (if (null? others) (list these) (cons (append these (list (first others))) (loop (rest others))))))
  (define new (typed-groups words known))
  (unless (= (length new) (length groups)) (cannot "This has a table in it. Every {cell} has to stay."))
  (define-values (changes gone added)      ; id -> its new tokens; ids; (cons id lines), what comes after a paragraph
    (for/fold ([changes (hash)] [gone '()] [added '()]) ([old (in-list groups)] [new (in-list new)] #:unless (equal? (map (lambda (l) (as-typed (map token-what (story-line-tokens l)))) old) (if (null? old) '() new)))
      (define (says l) (as-typed (map token-what (story-line-tokens l))))
      (define-values (start end) (same-ends (map says old) new))
      ;; there is always one left for what is new to stand beside
      (define-values (from to) (if (and (pair? old) (= (length old) (+ start end))) (if (positive? start) (values (sub1 start) end) (values start (sub1 end))) (values start end)))
      (define-values (was is) (values (drop-right (drop old from) to) (drop-right (drop new from) to)))
      (for ([l (in-list was)]) (unless (story-line-id l) (cannot "This line has something in it that cannot be changed here, such as a text box.")))
      (cond
        [(null? old) (if (equal? new '(())) (values changes gone added) (values changes gone (cons (cons #f new) added)))]
        [else
         (define both (min (length was) (length is)))
         (values (for/fold ([h changes]) ([l (in-list was)] [tokens (in-list is)]) (hash-set h (story-line-id l) (cons (story-line-tokens l) tokens)))
                 (append (map story-line-id (drop was both)) gone)
                 (if (> (length is) both) (cons (cons (story-line-id (list-ref was (sub1 both))) (drop is both)) added) added))])))
  (define whats-of (for/hash ([l (in-list lines)] #:when (story-line-id l)) (values (story-line-id l) (map token-what (story-line-tokens l)))))
  (define (new-line like tokens)
    (define old (if like (hash-ref whats-of (para-id like) '()) '()))
    (define new (meant old tokens))
    (fitted (with-tokens (para #f '() (and like (copied-ppr (para-ppr like))) '()) '() new) like old new))
  (define (changed-line p tokens typed)
    (define old (map token-what tokens))
    (define new (meant old typed))
    (fitted (with-tokens p tokens new) p old new))
  (define changed
    (map-paragraphs
     (lambda (p)
       (define change (hash-ref changes (para-id p) #f))
       (define after (assoc (para-id p) added))
       (cond [(member (para-id p) gone) '()]
             [else (cons (if change (changed-line p (car change) (cdr change)) p) (map (lambda (tokens) (new-line p tokens)) (if after (cdr after) '())))]))
     blocks))
  (define below (assoc #f added))
  (append changed (if below (map (lambda (tokens) (new-line #f tokens)) (cdr below)) '())))

;; (list from to bold? field?) each: letters that stand together as one.
(define (stretches l)
  (reverse
   (for/fold ([done '()]) ([s (in-list l)])
     (define before (and (pair? done) (first done)))
     (if (and before (not (fourth s)) (not (fourth before)) (= (second before) (first s)) (eq? (third before) (third s)))
         (cons (list (first before) (second s) (third s) #f) (rest done))
         (cons s done)))))
;; What does not show of the field whose result is there, too: Word gives a new result the look of the code.
(define (with-code-turned kids from to look)
  (define-values (new _at _stack)
    (for/fold ([new '()] [at 0] [stack '()] #:result (values (reverse new) at stack)) ([k (in-list kids)])
      (define-values (width after) (inline-width k stack))
      (define marks (if (run? k) (filter (lambda (i) (and (x? i) (memq (x-name i) '(w:fldChar w:instrText)))) (run-items k)) '()))
      (define ends? (for/or ([m (in-list marks)]) (equal? (x-attr m 'w:fldCharType) "end")))
      (values (cons (if (and (pair? marks) (zero? width) (= at (if ends? to from))) (look k) k) new) (+ at width) after)))
  new)
(define (on-its-own? blocks p) (for/or ([b (in-list blocks)]) (and (para? b) (equal? (para-id b) (para-id p)))))      ; and not in a table

;; Of what was typed, one for each of these.
(define (beside tokens items)
  (cond [(or (null? tokens) (null? items)) '()]
        [(and (eq? (token-what (first tokens)) 'right) (pair? (rest items))) (cons (first items) (beside (rest tokens) (cddr items)))]
        [else (cons (first items) (beside (rest tokens) (rest items)))]))
;; The letters as bold as they were typed. All lines are as typed otherwise.
(define (with-bold d blocks words)
  (define lines (lines-in d blocks))
  (define f (docx-formatting d))
  (define wanted (append-map (lambda (group) (parted group 'line #:key car)) (parted (typed-items words (known-in lines)) 'cell #:key car)))
  (define changes
    (for*/fold ([h (hash)]) ([(l w) (in-parallel (in-list lines) (in-list wanted))]
                             [turns (in-value (stretches (for/list ([t (in-list (story-line-tokens l))] [o (in-list (beside (story-line-tokens l) w))] #:unless (eq? (token-bold? t) (cdr o))) (list (token-from t) (token-to t) (cdr o) (symbol? (token-what t))))))]
                             #:when (and (pair? turns) (story-line-id l)))
      (hash-set h (story-line-id l)
        (lambda (p)
          (define ((turned bold?) r)
            (define (with-bold v) (struct-copy run r [rpr (set-rpr-property (set-rpr-property (run-rpr r) 'w:b v) 'w:bCs v)]))
            (define bare (with-bold #f))
            (cond [bold? (with-bold #t)]
                  ;; it can be bold by its style too
                  [(hash-ref (run-format f p bare) 'bold #f) (with-bold "0")]
                  [else bare]))
          (struct-copy para p
            [kids (for/fold ([kids (para-kids p)]) ([t (in-list turns)])
                    (define-values (from to look field?) (values (first t) (second t) (turned (third t)) (fourth t)))
                    (define its (map-runs-in-kids kids '() from to look))
                    (if field? (with-code-turned its from to look) its))])))))
  (if (hash-empty? changes) blocks (replace-paragraphs blocks changes)))

;; ---- the middle and the right ----------------------------------------------------------------------------------

;; A line has a place in the middle and one at the right end, or without a middle only that at the right: with both, a left part that goes over the middle, such as a wide
;; logo, would have the first tab go to the right end and the second off the page. With a middle its place is then between the two others.
;; How wide letters are is a guess here, on the large side, as nothing in this library knows fonts.
(define (stops-of f p) (hash-ref (paragraph-format f p) 'tabs '()))
(define (whole n) (inexact->exact (round n)))
(define (letter-width c)      ; to the size of the font
  (cond [(memv c (string->list "iljtfrI.,:;'|!()[] ")) 0.33] [(memv c (string->list "mwMW@%")) 0.9] [(char-upper-case? c) 0.68] [(char<? c #\u2E80) 0.54] [else 1]))
(define (extents-in p)        ; of its pictures, in twips
  (let walk ([o (para-kids p)])
    (cond [(pair? o) (append (walk (car o)) (walk (cdr o)))]
          [(run? o) (walk (run-items o))]
          [(rev? o) (walk (rev-kids o))]
          [(wrap? o) (walk (wrap-kids o))]
          [(and (x? o) (eq? (x-name o) 'wp:extent)) (list (/ (or (string->number (x-attr o 'cx "0") 10) 0) 635))]
          [(x? o) (walk (x-kids o))]
          [else '()])))
(define (placing d)      ; -> (ours? paragraph width), whether its places are as they are made here, and (placed paragraph width right-only?)
  (define f (docx-formatting d))
  (define (tokens-of p) (let ([lines (lines-in d (list (struct-copy para p [id "line"])))]) (if (pair? lines) (story-line-tokens (first lines)) '())))
  (define (middle p width)
    (define size (* 10 (or (let ([r (deep-first-run (para-kids p))]) (and r (hash-ref (run-format f p r) 'size #f))) 22)))
    (define-values (parts _pictures)
      (for/fold ([parts '(0)] [pictures (extents-in p)]) ([t (in-list (tokens-of p))])
        (define what (token-what t))
        (define (more w) (cons (+ w (first parts)) (rest parts)))
        (cond [(tab? what) (values (cons 0 parts) pictures)]
              [(char? what) (values (more (* size (letter-width what))) pictures)]
              [(and (eq? what 'picture) (pair? pictures)) (values (more (first pictures)) (rest pictures))]
              [(has-letters? what) (values (more (* size 1.1)) pictures)]
              [else (values parts pictures)])))
    (define-values (left its right) (apply values (take (append (reverse parts) '(0 0 0)) 3)))
    (define half (/ width 2))
    (define gap 120)
    (if (or (> (+ left gap (/ its 2)) half) (> (+ half (/ its 2) gap right) width))
        (whole (max 1 (min (/ (+ left (- width right)) 2) (sub1 width))))
        (whole half)))
  (define (ours? p width)
    (define stops (stops-of f p))
    (define (near? s n) (< (abs (- (second s) n)) 20))
    (cond [(equal? (map first stops) '("right")) (near? (first stops) width)]
          [(equal? (map first stops) '("center" "right")) (and (near? (second stops) width) (or (near? (first stops) (/ width 2)) (near? (first stops) (middle p width))))]
          [else #f]))
  (define (placed p width right-only?)
    (define tabs (filter (lambda (t) (tab? (token-what t))) (tokens-of p)))
    (define one-tab
      (if (and right-only? (= (length tabs) 2))
          (struct-copy para p [kids (taken-out (para-kids p) (token-from (second tabs)) (token-to (second tabs)))])
          p))
    (define wanted (append (if right-only? '() (list (list "center" (middle p width) #f))) (list (list "right" (whole width) #f))))
    ;; what its style says and is not wanted is cleared
    (define of-style (stops-of f (struct-copy para p [ppr (set-ppr-property (para-ppr p) 'w:tabs #f)])))
    (define cleared (for/list ([s (in-list of-style)] #:unless (member (second s) (map second wanted))) (list "clear" (second s) #f)))
    (define its (sort (append cleared (filter (lambda (s) (not (member s of-style))) wanted)) < #:key second))
    (define element (and (pair? its) (x 'w:tabs '() (for/list ([s (in-list its)]) (x 'w:tab (list (cons 'w:val (first s)) (cons 'w:pos (number->string (second s)))) '())))))
    (struct-copy para one-tab [ppr (set-ppr-property (para-ppr p) 'w:tabs element)]))
  (values ours? placed))
;; These lines of a part, or all, that had their places for the one width, with those for the other. change: what else is done to them.
(define (with-width d name was width #:lines [which #f] #:change [change values])
  (define blocks (blocks-of d name))
  (define-values (ours? placed) (placing d))
  (define whats (for/hash ([l (in-list (lines-in d blocks))] #:when (story-line-id l)) (values (story-line-id l) (map token-what (story-line-tokens l)))))
  (define (placed-now b)
    (define its (hash-ref whats (para-id b) '()))
    (define fits? (and (on-its-own? blocks b) (ormap tab? its) (ours? b was)))
    (define changed (change b))
    (if fits? (placed changed width (or (memq 'right its) (paired? its))) changed))
  (define new (map-paragraphs (lambda (b) (list (if (or (not which) (member (para-id b) which)) (placed-now b) b))) blocks))
  (if (equal? blocks new) d (with-content d name new)))
;; Name of a header or footer -> how wide the text is in the first section that has it.
(define (widths-in d)
  (for*/fold ([h (hash)]) ([(references page) (in-parallel (in-list (references-in-effect (section-elements d))) (in-list (docx-pages d)))]
                           [id (in-hash-values references)] [name (in-value (part-named d id))] #:when name)
    (if (hash-has-key? h name) h (hash-set h name (text-width page)))))
(define (with-widths-followed old new)
  (define before (widths-in old))
  (for/fold ([d new]) ([(name width) (in-hash (widths-in new))])
    (define was (hash-ref before name width))
    (if (= was width) d (with-width d name was width))))
(define (with-pages d which change) (with-widths-followed d (only:with-pages d which change)))
(define (without-section-break d i) (with-widths-followed d (only:without-section-break d i)))

;; ---- parts ----------------------------------------------------------------------------------------------------------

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
;; How many pages there are at least: Word's own number for all of them, where the file has it, and the breaks that are in the text.
(define (counts-in d section)
  (define t (docx->text d))
  (define s (word-text-string t))
  (define ends (append (sort (for*/list ([p (in-list (word-text-settings t))] #:when (eq? (third p) 'word-section) [i (in-range (first p) (second p))]) i) <) (list (string-length s))))
  (define counted      ; of each section
    (for/list ([from (in-list (cons 0 ends))] [to (in-list ends)])
      (add1 (for/sum ([c (in-string s (min from to) to)]) (if (char=? c #\page) 1 0)))))
  (define on-same-page (for/sum ([p (in-list (rest (docx-pages d)))]) (if (memq (page-start p) '(continuous column)) 1 0)))
  (define app (package-ref (docx-pkg d) "docProps/app.xml"))
  (define said (let ([m (and (bytes? app) (regexp-match #rx#"<Pages>([0-9]+)</Pages>" app))]) (if m (string->number (bytes->string/latin-1 (second m))) 1)))
  (define all (max said (- (apply + counted) on-same-page)))
  (hasheq 'pages all 'sectionpages (if (= (length counted) 1) all (list-ref counted section))))
;; The document with one, which may be new and empty, and its name.
(define (with-story-there d0 section kind type)
  (define there (part-in-effect d0 section kind type))
  (cond
    [there (values d0 there)]
    [else
     (define-values (d ids) (with-named-styles d0 (list (story-style kind))))
     (define name (free-name d kind))
     (define root (x (if (eq? kind 'header) 'w:hdr 'w:ftr) (list (cons 'xmlns:w wml-ns)) (list (x 'w:p '() (list (x 'w:pPr '() (list (item 'w:pStyle (first ids)))))))))
     (define-values (pk id) (package-with-new-part (docx-pkg d) (docx-main d) name (new-xdoc root) (relationship-of kind) (type-of-part kind)))
     (values (with-reference-to (struct-copy docx d [pkg pk]) 0 kind type id) name)]))
(define (with-story d0 section kind type words)
  (call-with-id-source d0
    (lambda ()
      (define-values (d name) (with-story-there d0 section kind type))
      (define blocks (blocks-of d name))
      (define new (parameterize ([current-counts (counts-in d section)]) (with-lines d blocks words (hash-ref (widths-in d) name))))
      (define changed (if (equal? new blocks) d (with-content d name new)))
      ;; read again, for the new lines are known by their names then
      (define as-lines (blocks-of changed name))
      (define as-typed (with-bold changed as-lines words))
      (if (eq? as-typed as-lines) changed (with-content changed name as-typed)))))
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
       (define its (with-reference-to (struct-copy docx d [pkg (if its-rels (package-set pk (rels-name new) its-rels) pk)]) section kind (string->symbol (cdar r)) id))
       (with-width its new (hash-ref (widths-in d) name) (hash-ref (widths-in its) new))])))

(define page-of-pages "Page {page} of {pages}")
(define (with-page-numbers d section)
  (define (words-of d type)
    (define name (part-in-effect d section 'footer type))
    (and name (words-in (lines-in d (blocks-of d name)))))
  (define without (filter (lambda (type) (not (regexp-match? #rx"{page}" (or (words-of d type) "")))) (if (docx-even-pages? d) '(default even) '(default))))
  (when (null? without) (cannot "The footer has page numbers already."))
  (for/fold ([d d]) ([type (in-list without)])
    (define words (or (words-of d type) ""))
    (define new (with-story d section 'footer type (string-append words (if (regexp-match? #rx"(^|{line})$" words) "" "{line}") (if (regexp-match? #px"[{]bold[}]((?![{]plain[}]).)*$" words) "{plain}" "") page-of-pages)))
    (define name (part-in-effect new section 'footer type))
    (define blocks (blocks-of new name))
    (define its (last (filter para? blocks)))
    (with-content new name (replace-paragraphs blocks (hash (para-id its) (lambda (p) (struct-copy para p [ppr (set-ppr-property (para-ppr p) 'w:jc "center")])))))))

;; ---- a picture ---------------------------------------------------------------------------------------------------------

(define (with-story-picture d0 section kind type bytes pixels)
  (call-with-id-source d0
    (lambda ()
      (define-values (d name) (with-story-there d0 section kind type))
      (define line (let ([lines (lines-in d (blocks-of d name))]) (and (pair? lines) (first lines))))
      (unless (and line (story-line-id line)) (cannot "The first line has something in it that cannot be changed here, such as a text box."))
      (define-values (new relation) (with-picture-part d name bytes))
      (define most-wide (/ (hash-ref (widths-in new) name) 2))
      (define one-there? (and (pair? (story-line-tokens line)) (eq? (token-what (first (story-line-tokens line))) 'picture)))
      (define (with-it p)
        (define-values (left right _split?) (cut-kids (if one-there? (taken-out (para-kids p) 0 1) (para-kids p)) '() 0))
        (struct-copy para p [kids (append left (list (picture-run relation pixels #:most-wide most-wide #:most-high 1080)) right)]))
      (define width (hash-ref (widths-in new) name))
      (with-width new name width width #:lines (list (story-line-id line)) #:change with-it))))

;; The first line's paragraph with the picture in it, by its part; two of #f when there is none.
(define (pictured d section kind type)
  (define name (part-in-effect d section kind type))
  (define line (and name (let ([lines (lines-in d (blocks-of d name))]) (and (pair? lines) (first lines)))))
  (define its (and line (story-line-id line) (findf (lambda (b) (and (para? b) (equal? (para-id b) (story-line-id line)))) (blocks-of d name))))
  (if (and its (picture-of its)) (values name its) (values #f #f)))
(define (docx-story-picture d section kind type)
  (define-values (_name its) (pictured d section kind type))
  (and its (rest (picture-of its))))
(define (with-story-picture-changed d section kind type change)
  (define-values (name its) (pictured d section kind type))
  (unless its (cannot "There is no picture here that can be changed."))
  (define width (hash-ref (widths-in d) name))
  ;; what stands in the middle and at the right goes by how wide the picture is
  (with-width d name width width #:lines (list (para-id its)) #:change (lambda (p) (with-picture-of p change))))
(define (with-story-picture-width d section kind type wide) (with-story-picture-changed d section kind type (given-width wide)))
(define (with-story-picture-description d section kind type about) (with-story-picture-changed d section kind type (given-description about)))
