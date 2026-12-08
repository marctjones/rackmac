#lang racket/base
;; Formatting commands for a Word document (docs/RICH-DOCUMENTS-DESIGN.md §3.3 rule 6, rd-surface-edit
;; #449): the policy that ops.rkt's primitives (`set-run-property`, `set-paragraph-property`,
;; `apply-style`, `set-list-level`) leave to "the editing commands". Each function takes the edit state
;; and a range of locators `((id . offset) . (id . offset))` and returns `(values state changes)`, as the
;; core's operations do, so undo, redo, track mode and the view's per-paragraph patching all keep working:
;; everything goes through those operations, inside one `edit-group` (one undo step per command).
;;
;; - Bold, Italic, Strikethrough and Underline toggle against what the text *shows* (the projection's
;;   spans, which resolve the style chain): all of the range on means off, anything else means on.
;;   Turning off removes the direct property; when a style still makes the text bold (a heading), it writes
;;   w:b w:val="0" (w:u "none") so the direct property wins, as Word does.
;; - Alignment, indents and spacing are per paragraph. w:ind and w:spacing hold several attributes in one
;;   element, so a change is merged into the attributes the paragraph already has (a hanging indent or a
;;   space before survives a change of line spacing).
;; - Indent is a list level for a numbered paragraph and w:ind elsewhere, as in Word.
;; - Lists reuse a w:num of the document whose first level is the wanted kind; one is made (in
;;   numbering.xml, created if the file has none) only when there is none.
;; - Hyperlinks wrap whole runs in w:hyperlink with an external relationship; not in track mode.
(require racket/list racket/string
         "xml.rkt" "package.rkt" "model.rkt" "styles.rkt" "projection.rkt" "numbering.rkt"
         "ops.rkt" (submod "ops.rkt" internals))
(provide selection-format paragraph-state
         toggle-run-format
         set-alignment change-indent set-line-spacing toggle-space
         style-id-for paragraph-style-ids set-paragraph-style
         list-kind-of toggle-list change-list-level set-hyperlink hyperlink-at
         (struct-out para-state))

;; ---- reading the document ----------------------------------------------------------------------

(define (current-views d)
  (define pv (projection-paragraphs (projection-blocks (docx-projection d))))
  (for/hash ([v (in-list pv)]) (values (para-view-id v) v)))

(define (para-by-id d id) (for/first ([p (in-list (all-paragraphs (docx-body d)))] #:when (equal? (para-id p) id)) p))

;; The paragraph ids a range touches, in order.
(define (range-ids d range)
  (for/list ([pc (in-list (range-pieces d range))]) (para-id (car pc))))

;; The spans of text a range covers: a list of (cons para-view-props span) with a positive overlap (or,
;; for an empty range, the span the caret is in).
(define (range-spans d range)
  (define views (current-views d))
  (for*/list ([pc (in-list (range-pieces d range))]
              [v (in-value (hash-ref views (para-id (car pc)) #f))]
              #:when v
              [sp (in-list (para-view-spans v))]
              #:when (let ([s (cadr pc)] [e (caddr pc)])
                       (and (memq (span-kind sp) '(text tab))
                            (if (= s e) (and (<= (span-start sp) s) (< s (span-end sp)))
                                (and (< (span-start sp) e) (> (span-end sp) s))))))
    sp))

(define (flag-on? kind props)
  (case kind
    [(underline) (let ([u (hash-ref props 'underline #f)]) (and u (not (equal? u "none")) #t))]
    [else (and (hash-ref props kind #f) #t)]))

;; The formatting of the text a range covers: a hash of 'bold 'italic 'underline 'strike, each #t (all
;; of it), #f (none) or 'mixed; empty when the range covers no text.
(define (selection-format st range)
  (define sps (range-spans (edit-state-docx st) range))
  (for/hasheq ([k (in-list '(bold italic underline strike))] #:when (pair? sps))
    (define ons (map (lambda (sp) (flag-on? k (span-props sp))) sps))
    (values k (cond [(andmap values ons) #t] [(ormap values ons) 'mixed] [else #f]))))

;; ---- runs --------------------------------------------------------------------------------------

(define kind-element (hasheq 'bold 'w:b 'italic 'w:i 'strike 'w:strike 'underline 'w:u))

(define (all-on? st range kind)
  (define sps (range-spans (edit-state-docx st) range))
  (and (pair? sps) (andmap (lambda (sp) (flag-on? kind (span-props sp))) sps)))

;; Toggles kind ('bold 'italic 'underline 'strike) over range; an empty range changes nothing.
;; `on` forces the direction (#t on, #f off); the default is the toggle.
(define (toggle-run-format st range kind #:on [on 'toggle])
  (define el (hash-ref kind-element kind))
  (define want (if (eq? on 'toggle) (not (all-on? st range kind)) on))
  (edit-group st
    (lambda (st)
      (cond
        [want (set-run-property st range el (if (eq? kind 'underline) "single" #t))]
        [else
         (define-values (st1 ch1) (set-run-property st range el #f))
         (cond
           [(for/or ([sp (in-list (range-spans (edit-state-docx st1) range))]) (flag-on? kind (span-props sp)))
            (define-values (st2 ch2) (set-run-property st1 range el (if (eq? kind 'underline) "none" "0")))
            (values st2 (merge-changes ch1 ch2))]
           [else (values st1 ch1)])]))))

;; ---- paragraphs --------------------------------------------------------------------------------

(struct para-state (jc indent-left indent-first line-rule line before after list-kind level) #:transparent)

;; What the first paragraph of the range shows (the toolbar's and menu's state).
(define (paragraph-state st range)
  (define d (edit-state-docx st))
  (define f (docx-formatting d))
  (define id (car (range-ids d range)))
  (define p (para-by-id d id))
  (define h (paragraph-format f p))
  (para-state (hash-ref h 'jc "left") (hash-ref h 'ind-left 0)
              (- (hash-ref h 'ind-first-line 0) (hash-ref h 'ind-hanging 0))
              (hash-ref h 'line-rule #f) (hash-ref h 'line #f)
              (hash-ref h 'spacing-before 0) (hash-ref h 'spacing-after 0)
              (list-kind-of d p) (and (hash-ref h 'num-id #f) (hash-ref h 'ilvl 0))))

;; Applies (f st id) for each id in turn, as one undo step.
(define (for-each-paragraph st range f)
  (define ids (range-ids (edit-state-docx st) range))
  (edit-group st
    (lambda (st)
      (for/fold ([st st] [ch no-changes]) ([id (in-list ids)])
        (define-values (st2 ch2) (f st id))
        (values st2 (merge-changes ch ch2))))))

(define (set-alignment st range jc)       ; jc: "left" "center" "right" "both"
  (for-each-paragraph st range (lambda (st id) (set-paragraph-property st id 'w:jc jc))))

;; The attributes of element `name` in paragraph p's direct properties, or '().
(define (direct-attrs p name)
  (define el (and (para-ppr p) (x-kid (para-ppr p) name)))
  (if el (x-attrs el) '()))

;; attrs with each (name . value) of `changes` put in; a #f value removes it. `drop` names go too.
(define (merge-attrs attrs changes [drop '()])
  (define kept (filter (lambda (a) (and (not (memq (car a) drop)) (not (assq (car a) changes)))) attrs))
  (append kept (filter cdr changes)))

(define twips-step 720)

;; Indent (+1) or outdent (-1): a numbered paragraph moves a list level; the others move w:ind's left
;; edge by half an inch (never below zero).
(define (change-indent st range dir)
  (define d (edit-state-docx st))
  (define f (docx-formatting d))
  (for-each-paragraph st range
    (lambda (st id)
      (define p (para-by-id (edit-state-docx st) id))
      (define h (paragraph-format f p))
      (cond
        [(and (hash-ref h 'num-id #f) (not (equal? (hash-ref h 'num-id) "0")))
         (define lv (+ (hash-ref h 'ilvl 0) dir))
         (if (<= 0 lv 8) (set-list-level st id #f lv) (values st no-changes))]
        [else
         (define left (hash-ref h 'ind-left 0))
         (define new (max 0 (+ left (* dir twips-step))))
         (if (= new left)
             (values st no-changes)
             (set-paragraph-property st id 'w:ind
                                     (merge-attrs (direct-attrs p 'w:ind) (list (cons 'w:left (number->string new))) '(w:start))))]))))

;; Line spacing as a multiple of single: 1, 1.5, 2 (w:line in 240ths, rule auto).
(define (set-line-spacing st range multiple)
  (for-each-paragraph st range
    (lambda (st id)
      (define p (para-by-id (edit-state-docx st) id))
      (set-paragraph-property st id 'w:spacing
                              (merge-attrs (direct-attrs p 'w:spacing)
                                           (list (cons 'w:line (number->string (inexact->exact (round (* 240 multiple)))))
                                                 (cons 'w:lineRule "auto")))))))

;; Space before or after (which: 'before 'after): 12 pt when the first paragraph has none, else none.
(define (toggle-space st range which)
  (define d (edit-state-docx st))
  (define f (docx-formatting d))
  (define key (if (eq? which 'before) 'spacing-before 'spacing-after))
  (define attr (if (eq? which 'before) 'w:before 'w:after))
  (define first-p (para-by-id d (car (range-ids d range))))
  (define now (hash-ref (paragraph-format f first-p) key 0))
  (define new (if (> now 0) "0" "240"))
  (for-each-paragraph st range
    (lambda (st id)
      (define p (para-by-id (edit-state-docx st) id))
      (set-paragraph-property st id 'w:spacing
                              (merge-attrs (direct-attrs p 'w:spacing) (list (cons attr new)) '(w:beforeAutospacing w:afterAutospacing))))))

;; ---- styles ------------------------------------------------------------------------------------

(define (styles-of d) (parse-styles (part-root d "styles")))

;; The style id of the paragraph style called `name` ("Heading 1", "Normal", case-insensitive), or #f.
(define (style-id-for d name)
  (define s (styles-of d))
  (for/first ([st (in-hash-values (styles-table s))]
              #:when (and (equal? (style-type st) "paragraph")
                          (string-ci=? (or (style-name st) (style-id st)) name)))
    (style-id st)))

;; (id . name) of the document's paragraph styles, sorted by name.
(define (paragraph-style-ids d)
  (sort (for/list ([st (in-hash-values (styles-table (styles-of d)))] #:when (equal? (style-type st) "paragraph"))
          (cons (style-id st) (or (style-name st) (style-id st))))
        string-ci<? #:key cdr))

;; Applies paragraph style `id` to every paragraph of the range; #f removes the direct style (Normal).
(define (set-paragraph-style st range id)
  (define d (edit-state-docx st))
  (define default (styles-default-para (styles-of d)))
  (for-each-paragraph st range
    (lambda (st pid)
      (if (or (not id) (equal? id default))
          (set-paragraph-property st pid 'w:pStyle #f)
          (apply-style st pid id)))))

;; ---- lists -------------------------------------------------------------------------------------

;; 'bullet, 'number, 'other or #f (not in a list) for a paragraph.
(define (list-kind-of d p)
  (define f (docx-formatting d))
  (define h (paragraph-format f p))
  (define num-id (hash-ref h 'num-id #f))
  (cond
    [(or (not num-id) (equal? num-id "0")) #f]
    [else (num-level-kind (formatting-numbering f) num-id (hash-ref h 'ilvl 0))]))

(define (num-level-kind numbering num-id ilvl)
  (define lvl-el (and numbering (or (level-element numbering num-id ilvl) (level-element numbering num-id 0))))
  (define fmt (and lvl-el (let ([k (x-kid lvl-el 'w:numFmt)]) (and k (x-attr k 'w:val)))))
  (cond [(not fmt) 'number] [(equal? fmt "bullet") 'bullet] [(equal? fmt "none") 'other] [else 'number]))

;; The w:lvl element for numId at ilvl: the num's abstractNum, with a lvlOverride's own definition first.
(define (level-element numbering num-id ilvl)
  (define num (for/first ([n (in-list (x-kids-named numbering 'w:num))] #:when (equal? (x-attr n 'w:numId) num-id)) n))
  (define abs-id (and num (let ([a (x-kid num 'w:abstractNumId)]) (and a (x-attr a 'w:val)))))
  (define abs (and abs-id (for/first ([a (in-list (x-kids-named numbering 'w:abstractNum))] #:when (equal? (x-attr a 'w:abstractNumId) abs-id)) a)))
  (define ov (and num (for/first ([o (in-list (x-kids-named num 'w:lvlOverride))] #:when (equal? (x-attr o 'w:ilvl) (number->string ilvl))) o)))
  (or (and ov (x-kid ov 'w:lvl))
      (and abs (for/first ([l (in-list (x-kids-named abs 'w:lvl))] #:when (equal? (x-attr l 'w:ilvl) (number->string ilvl))) l))))

;; A numId whose level 0 is `kind` ('bullet or 'number), or #f.
(define (find-num d kind)
  (define numbering (part-root d "numbering"))
  (and numbering
       (for/first ([n (in-list (x-kids-named numbering 'w:num))]
                   #:when (eq? (num-level-kind numbering (x-attr n 'w:numId) 0) kind))
         (string->number (x-attr n 'w:numId)))))

(define (toggle-list st range kind)       ; kind: 'bullet or 'number
  (define d (edit-state-docx st))
  (define ids (range-ids d range))
  (define all-kind? (andmap (lambda (id) (eq? (list-kind-of d (para-by-id d id)) kind)) ids))
  (cond
    [all-kind?
     (for-each-paragraph st range (lambda (st id) (set-list-level st id #f #f)))]
    [else
     (define existing (find-num d kind))
     (edit-group st
       (lambda (st)
         (define-values (st1 num-id)
           (if existing
               (values st existing)
               (add-list-definition st kind)))
         (for/fold ([st st1] [ch no-changes]) ([id (in-list ids)])
           (define-values (st2 ch2) (set-list-level st id num-id 0))
           (values st2 (merge-changes ch ch2)))))]))

(define (change-list-level st range dir)
  (change-indent st range dir))

;; ---- defining a list (numbering.xml) -----------------------------------------------------------

(define numbering-type "http://schemas.openxmlformats.org/officeDocument/2006/relationships/numbering")
(define numbering-content-type "application/vnd.openxmlformats-officedocument.wordprocessingml.numbering+xml")

(define (level-xml i kind)
  (define left (* 720 (add1 i)))
  (define bullets '("•" "o" "▪"))
  (define fmts '("decimal" "lowerLetter" "lowerRoman"))
  (x 'w:lvl (list (cons 'w:ilvl (number->string i)))
     (list (x 'w:start '((w:val . "1")) '())
           (x 'w:numFmt (list (cons 'w:val (if (eq? kind 'bullet) "bullet" (list-ref fmts (modulo i 3))))) '())
           (x 'w:lvlText (list (cons 'w:val (if (eq? kind 'bullet) (list-ref bullets (modulo i 3)) (format "%~a." (add1 i))))) '())
           (x 'w:lvlJc '((w:val . "left")) '())
           (x 'w:pPr '() (list (x 'w:ind (list (cons 'w:left (number->string left)) (cons 'w:hanging "360")) '()))))))

;; Adds an abstractNum and a num of `kind` to numbering.xml (making the part when the file has none);
;; -> (values state new-numId). The package edit is committed as one document change.
(define (add-list-definition st kind)
  (define d (edit-state-docx st))
  (define pk (docx-pkg d))
  (define main (docx-main d))
  (define rel (for/first ([r (in-list (part-rels pk main))] #:when (equal? (rel-type r) numbering-type)) r))
  (define dir (let ([m (regexp-match #rx"^(.*/)[^/]*$" main)]) (if m (cadr m) "")))
  (define name (if rel (resolve-target main (rel-target rel)) (string-append dir "numbering.xml")))
  (define xd (package-xdoc pk name))
  (define root (and xd (xdoc-root xd)))
  (define existing-kids (if root (x-kids root) '()))
  (define (max-attr els attr) (for/fold ([m 0]) ([e (in-list els)] #:when (x? e)) (max m (or (string->number (or (x-attr e attr) "")) 0))))
  (define abs-id (add1 (max-attr (filter (lambda (k) (and (x? k) (eq? (x-name k) 'w:abstractNum))) existing-kids) 'w:abstractNumId)))
  (define num-id (add1 (max-attr (filter (lambda (k) (and (x? k) (eq? (x-name k) 'w:num))) existing-kids) 'w:numId)))
  (define abs-el (x 'w:abstractNum (list (cons 'w:abstractNumId (number->string abs-id)))
                    (cons (x 'w:multiLevelType '((w:val . "hybridMultilevel")) '())
                          (for/list ([i (in-range 9)]) (level-xml i kind)))))
  (define num-el (x 'w:num (list (cons 'w:numId (number->string num-id)))
                    (list (x 'w:abstractNumId (list (cons 'w:val (number->string abs-id))) '()))))
  ;; every w:abstractNum comes before any w:num
  (define-values (abstracts others) (partition (lambda (k) (and (x? k) (eq? (x-name k) 'w:abstractNum))) existing-kids))
  (define-values (nums rest) (partition (lambda (k) (and (x? k) (eq? (x-name k) 'w:num))) others))
  (define new-kids (append rest abstracts (list abs-el) nums (list num-el)))
  (define w-ns "http://schemas.openxmlformats.org/wordprocessingml/2006/main")
  (define new-doc
    (if xd
        (struct-copy xdoc xd [root (struct-copy x root [kids new-kids])])
        (xdoc 'utf-8 "version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"" "\r\n" '()
              (x 'w:numbering (list (cons 'xmlns:w w-ns)) new-kids) '())))
  (define pk1 (package-set pk name new-doc))
  (define pk2
    (cond
      [(package-xdoc pk1 "[Content_Types].xml")
       => (lambda (ct)
            (define r (xdoc-root ct))
            (define declared? (for/or ([k (in-list (x-elements r))])
                                (and (eq? (x-name k) 'Override) (string-ci=? (string-trim (or (x-attr k 'PartName) "") "/" #:right? #f) name))))
            (if declared? pk1
                (package-set pk1 "[Content_Types].xml"
                             (struct-copy xdoc ct [root (struct-copy x r [kids (append (x-kids r)
                                                                                      (list (x 'Override (list (cons 'PartName (string-append "/" name))
                                                                                                               (cons 'ContentType numbering-content-type)) '())))])]))))]
      [else pk1]))
  (define pk3
    (cond
      [rel pk2]
      [else
       (define rels-part (rels-name main))
       (define rx (package-xdoc pk2 rels-part))
       (define next-n (add1 (for/fold ([m 0]) ([r (in-list (part-rels pk2 main))])
                              (define n (let ([mt (regexp-match #px"^rId([0-9]+)$" (or (rel-id r) ""))]) (and mt (string->number (cadr mt)))))
                              (if n (max m n) m))))
       (define new-rel (x 'Relationship (list (cons 'Id (format "rId~a" next-n)) (cons 'Type numbering-type)
                                              (cons 'Target (substring name (string-length dir)))) '()))
       (package-set pk2 rels-part
                    (if rx
                        (struct-copy xdoc rx [root (struct-copy x (xdoc-root rx) [kids (append (x-kids (xdoc-root rx)) (list new-rel))])])
                        (xdoc 'utf-8 "version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"" "\r\n" '()
                              (x 'Relationships (list (cons 'xmlns "http://schemas.openxmlformats.org/package/2006/relationships")) (list new-rel)) '())))]))
  (define-values (st2 ch) (commit-docx st (struct-copy docx d [pkg pk3])))
  (values st2 num-id))

;; ---- links -------------------------------------------------------------------------------------

(define hyperlink-type "http://schemas.openxmlformats.org/officeDocument/2006/relationships/hyperlink")

;; The address of the external link that holds position loc, or #f.
(define (hyperlink-at st loc)
  (define d (edit-state-docx st))
  (define p (para-by-id d (car loc)))
  (define v (hash-ref (current-views d) (car loc) #f))
  (define sp (and v (for/first ([sp (in-list (para-view-spans v))]
                                #:when (and (span-link sp) (<= (span-start sp) (cdr loc)) (<= (cdr loc) (span-end sp))))
               sp)))
  (define link (and sp (span-link sp)))
  (cond
    [(not link) #f]
    [else (define r (for/first ([r (in-list (part-rels (docx-pkg d) (docx-main d)))] #:when (equal? (rel-id r) link)) r))
          (if r (rel-target r) link)]))

;; The relationship id for an external address, adding it to the main part's rels when new.
(define (with-link-rel d url)
  (define pk (docx-pkg d))
  (define main (docx-main d))
  (define rels (part-rels pk main))
  (define existing (for/first ([r (in-list rels)] #:when (and (equal? (rel-type r) hyperlink-type) (equal? (rel-target r) url) (equal? (rel-mode r) "External"))) r))
  (cond
    [existing (values d (rel-id existing))]
    [else
     (define n (add1 (for/fold ([m 0]) ([r (in-list rels)])
                       (define k (let ([mt (regexp-match #px"^rId([0-9]+)$" (or (rel-id r) ""))]) (and mt (string->number (cadr mt)))))
                       (if k (max m k) m))))
     (define id (format "rId~a" n))
     (define rels-part (rels-name main))
     (define rx (package-xdoc pk rels-part))
     (define new-rel (x 'Relationship (list (cons 'Id id) (cons 'Type hyperlink-type) (cons 'Target url) (cons 'TargetMode "External")) '()))
     (define pk2 (package-set pk rels-part
                              (if rx
                                  (struct-copy xdoc rx [root (struct-copy x (xdoc-root rx) [kids (append (x-kids (xdoc-root rx)) (list new-rel))])])
                                  (xdoc 'utf-8 "version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"" "\r\n" '()
                                        (x 'Relationships (list (cons 'xmlns "http://schemas.openxmlformats.org/package/2006/relationships")) (list new-rel)) '()))))
     (values (struct-copy docx d [pkg pk2]) id)]))

;; Makes the text of range (inside one paragraph) a link to `url`; a #f url takes the link off. Runs get
;; the document's "Hyperlink" character style, or blue and underlined when it has none. Not in track mode.
(define (set-hyperlink st range url)
  (when (edit-state-track st) (refuse "links are not tracked yet: turn Track Changes off to add or remove one"))
  (define d (edit-state-docx st))
  (define pieces (range-pieces d range))
  (unless (= (length pieces) 1) (refuse "a link goes on text within one paragraph"))
  (define pc (car pieces))
  (define s (cadr pc))
  (define e (caddr pc))
  (when (= s e) (refuse "select the text to make into a link"))
  (define-values (d1 rid) (if url (with-link-rel d url) (values d #f)))
  (define char-style (for/first ([st (in-hash-values (styles-table (styles-of d)))]
                                 #:when (and (equal? (style-type st) "character") (string-ci=? (or (style-name st) "") "Hyperlink")))
                       (style-id st)))
  (define (style-run r)
    (define rpr (run-rpr r))
    (define r1 (set-rpr-property rpr 'w:rStyle (and url char-style char-style)))
    (define r2 (if (and url (not char-style))
                   (set-rpr-property (set-rpr-property r1 'w:color '((w:val . "0563C1"))) 'w:u "single")
                   (if (and (not url) (not char-style))
                       (set-rpr-property (set-rpr-property r1 'w:color #f) 'w:u #f)
                       r1)))
    (struct-copy run r [rpr r2]))
  (define table
    (hash (para-id (car pc))
          (lambda (p)
            (define-values (L rest) (let-values ([(l r sp) (cut-kids (para-kids p) '() s)]) (values l r)))
            (define-values (M R) (let-values ([(l r sp) (cut-kids rest '() (- e s))]) (values l r)))
            (define (link-wrap? k) (and (wrap? k) (eq? (wrap-name k) 'w:hyperlink)))
            (define (plain? k) (or (and (run? k) (extendable? k)) (and (x? k) (memq (x-name k) marker-names))))
            (define new-m
              (cond
                [(and (= (length M) 1) (link-wrap? (car M)))             ; the range is a whole link: change or remove it
                 (define w (car M))
                 (define inner (map (lambda (k) (if (run? k) (style-run k) k)) (wrap-kids w)))
                 (if url
                     (list (struct-copy wrap w [attrs (cons (cons 'r:id rid) (filter (lambda (a) (not (memq (car a) '(r:id w:anchor)))) (wrap-attrs w)))]
                                        [kids inner]))
                     inner)]
                [(andmap plain? M)
                 (cond [url (list (wrap 'w:hyperlink (list (cons 'r:id rid) (cons 'w:history "1"))
                                        (map (lambda (k) (if (run? k) (style-run k) k)) M)))]
                       [else M])]
                [else (refuse "that text cannot be made a link (it holds a field, a link or a tracked change)")]))
            (struct-copy para p [kids (append L new-m R)]))))
  (commit-docx st (with-body d1 (replace-paragraphs (docx-body d1) table))))
