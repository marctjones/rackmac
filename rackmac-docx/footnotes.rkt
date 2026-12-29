#lang racket/base
;; Footnotes put in and changed (docs/WORD-PROCESSOR.md), in the document itself. Places are those of the text that text.rkt gives, where a note is one character.
;; One whose mark is deleted goes from the file when that is written (leftovers.rkt).
(require racket/contract/base racket/list racket/string
         "looks.rkt" "model.rkt" "package.rkt" "references.rkt" "xml.rkt" (submod "ops.rkt" internals) (only-in "ops.rkt" call-with-id-source paragraph-length) (only-in "text.rkt" docx-footnotes note-blocks word-text?) (only-in "write.rkt" docx-with-text))
(provide (contract-out
          [with-footnote (-> docx? exact-nonnegative-integer? string? track/c docx?)]
          ;; at: where the mark of the footnote or endnote is.
          [with-note-changed (-> docx? exact-nonnegative-integer? string? docx?)]
          ;; The footnotes with these names, as docx-footnotes has them, changed to these texts. One that is not in the file is passed over.
          [with-footnote-texts (-> docx? (hash/c string? word-text?) docx?)]))

(define (cannot why) (raise-user-error why))
(define (item name value) (x name (list (cons 'w:val value)) '()))
(define relationship "http://schemas.openxmlformats.org/officeDocument/2006/relationships/footnotes")
(define its-type "application/vnd.openxmlformats-officedocument.wordprocessingml.footnotes+xml")
(define its-styles
  (list (list "footnote text" (x 'w:style '((w:type . "paragraph") (w:styleId . "FootnoteText"))
                                 (list (item 'w:name "footnote text") (x 'w:pPr '() (list (x 'w:spacing '((w:after . "0") (w:line . "240") (w:lineRule . "auto")) '())))
                                       (x 'w:rPr '() (list (item 'w:sz "20") (item 'w:szCs "20"))))))
        (list "footnote reference" (x 'w:style '((w:type . "character") (w:styleId . "FootnoteReference"))
                                      (list (item 'w:name "footnote reference") (x 'w:rPr '() (list (item 'w:vertAlign "superscript"))))))))

(define (part-of d kind)
  (define r (for/first ([r (in-list (part-rels (docx-pkg d) (docx-main d)))] #:when (string-suffix? (or (rel-type r) "") (string-append "/" kind))) r))
  (and r (resolve-target (docx-main d) (rel-target r))))
(define empty-notes
  (let ([line (lambda (id kind mark) (x 'w:footnote (list (cons 'w:type kind) (cons 'w:id id)) (list (x 'w:p '() (list (x 'w:r '() (list (x mark '() '()))))))))])
    (new-xdoc (x 'w:footnotes '((xmlns:w . "http://schemas.openxmlformats.org/wordprocessingml/2006/main"))
                 (list (line "-1" "separator" 'w:separator) (line "0" "continuationSeparator" 'w:continuationSeparator))))))

(define (with-footnote d0 at words track)
  (call-with-id-source d0
    (lambda ()
      (define place (place-in d0 at))
      (define-values (d ids) (with-named-styles d0 its-styles))
      (define name (or (part-of d "footnotes") (regexp-replace #rx"[^/]*$" (docx-main d) "footnotes.xml")))
      (define xd (or (package-xdoc (docx-pkg d) name) empty-notes))
      (define root (xdoc-root xd))
      (unless (eq? (x-name root) 'w:footnotes) (cannot "The footnotes of this file are written in a way that Rackmac cannot add to."))
      (define id (number->string (add1 (apply max 0 (filter exact-integer? (map (lambda (n) (string->number (x-attr n 'w:id "0"))) (x-elements root)))))))
      (define mark (x 'w:rPr '() (list (item 'w:rStyle (second ids)))))
      (define note
        (x 'w:footnote (list (cons 'w:id id))
           (list (x 'w:p '() (list (x 'w:pPr '() (list (item 'w:pStyle (first ids))))
                                   (x 'w:r '() (list mark (x 'w:footnoteRef '() '())))
                                   (x 'w:r '() (list (mk-t (string-append " " words)))))))))
      (define with-note
        (struct-copy docx d [pkg (package-with-part (docx-pkg d) (docx-main d) name (struct-copy xdoc xd [root (struct-copy x root [kids (append (x-kids root) (list note))])])
                                                    relationship its-type)]))
      (put-in with-note place (lambda (_look) (list (run '() mark (list (x 'w:footnoteReference (list (cons 'w:id id)) '()))))) track))))

;; Only what is different is written, so that the formatting of the rest stays.
(define (with-note-changed d at words)
  (define place (place-in d at))
  (define p (findf (lambda (p) (equal? (para-id p) (car place))) (all-paragraphs (docx-body d))))
  (define-values (_before after _split?) (cut-kids (para-kids p) '() (cdr place) #:any-depth? #t))
  (define reference
    (let find ([es (map block->x (list (struct-copy para p [kids after])))])
      (for/or ([e (in-list es)] #:when (x? e)) (if (memq (x-name e) '(w:footnoteReference w:endnoteReference)) e (find (x-kids e))))))
  (unless reference (cannot "There is no footnote here."))
  (define-values (kind element) (if (eq? (x-name reference) 'w:footnoteReference) (values "footnotes" 'w:footnote) (values "endnotes" 'w:endnote)))
  (define name (part-of d kind))
  (define xd (and name (package-xdoc (docx-pkg d) name)))
  (define (its? e) (and (x? e) (eq? (x-name e) element) (equal? (x-attr e 'w:id) (x-attr reference 'w:id))))
  (define note (and xd (findf its? (x-kids (xdoc-root xd)))))
  (define blocks (if note (x->blocks (x-kids note)) '()))
  (define lines (filter para? blocks))
  ;; the note's own number stands in front of its words, and is one place that is no letter
  (define (its-mark? k) (and (run? k) (ormap (lambda (i) (and (x? i) (memq (x-name i) '(w:footnoteRef w:endnoteRef)) #t)) (run-items k))))
  (define mark (if (and (pair? lines) (ormap its-mark? (takef (para-kids (first lines)) (lambda (k) (or (its-mark? k) (string=? (para-text (para #f '() #f (list k))) "")))))) 1 0))
  (unless (and (= (length lines) 1) (= (length (filter (lambda (b) (or (para? b) (tbl? b))) blocks)) 1)
               (= (- (paragraph-length (first lines)) mark) (string-length (para-text (first lines) #:view 'all))))
    (cannot "This note has more in it than one paragraph of words, and can only be changed in Word."))
  (define line (first lines))
  (when (let tracked? ([ks (para-kids line)]) (for/or ([k (in-list ks)]) (or (rev? k) (and (wrap? k) (tracked? (wrap-kids k))))))
    (cannot "This note has tracked changes in it, and can only be changed in Word."))
  (define old (para-text line #:view 'all))
  (define-values (from to) (let ([m (regexp-match-positions #px"^\\s*(.*?)\\s*$" old)]) (values (car (second m)) (cdr (second m)))))
  (define shorter (min (- to from) (string-length words)))
  (define same-start (or (for/first ([i (in-range shorter)] #:unless (char=? (string-ref old (+ from i)) (string-ref words i))) i) shorter))
  (define same-end
    (or (for/first ([i (in-range (- shorter same-start))] #:unless (char=? (string-ref old (- to i 1)) (string-ref words (- (string-length words) i 1)))) i) (- shorter same-start)))
  (define-values (a b new) (values (+ mark from same-start) (+ mark (- to same-end)) (substring words same-start (- (string-length words) same-end))))
  (define without (if (= a b) (para-kids line) (delete-in-kids (para-kids line) '() a b (covered-fields (para-kids line) a b))))
  (define changed (struct-copy para line [kids (if (string=? new "") without (insert-into-kids without a (text->items new)))]))
  (define made (struct-copy x note [kids (for/list ([b (in-list blocks)]) (block->x (if (eq? b line) changed b)))]))
  (define root (xdoc-root xd))
  (struct-copy docx d [pkg (package-set (docx-pkg d) name (struct-copy xdoc xd [root (struct-copy x root [kids (for/list ([k (in-list (x-kids root))]) (if (its? k) made k))])]))]))

(define (with-footnote-texts d0 texts)
  (define name (part-of d0 "footnotes"))
  (define before (if (and name (positive? (hash-count texts))) (docx-footnotes d0) (hash)))
  (for/fold ([d d0]) ([(id text) (in-hash texts)] #:when (and (hash-has-key? before id) (not (equal? text (hash-ref before id)))))
    (define xd (package-xdoc (docx-pkg d) name))
    (define (its? e) (and (x? e) (eq? (x-name e) 'w:footnote) (equal? (x-attr e 'w:id) id)))
    (define changed (docx-with-text (docx-with-body d (note-blocks name id (findf its? (x-kids (xdoc-root xd))))) text #:part name))
    ;; a style or a list that the text has now may be new in the file
    (define now (package-xdoc (docx-pkg changed) name))
    (define root (xdoc-root now))
    (struct-copy docx (docx-with-body changed (docx-body d))
      [pkg (package-set (docx-pkg changed) name
                        (struct-copy xdoc now [root (struct-copy x root [kids (for/list ([k (in-list (x-kids root))]) (if (its? k) (struct-copy x k [kids (map block->x (docx-body changed))]) k))])]))])))
