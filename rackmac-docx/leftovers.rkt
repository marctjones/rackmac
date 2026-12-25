#lang racket/base
;; What a changed document no longer uses goes from its file (docs/WORD-PROCESSOR.md): anybody who unpacks a .docx can read all of its parts, so what a person deleted
;; must not be in one that nothing shows. These are the words of notes whose mark is gone, relationships that nothing names, such as the address of a link, and the
;; parts that nothing leads to then, such as a picture. What a tracked change deleted is in use, and stays.
(require racket/contract/base racket/list racket/string "model.rkt" "package.rkt" "xml.rkt")
(provide (contract-out
          [without-leftovers (-> docx? docx?)]
          ;; for scrub.rkt. name: of the part whose relationships they are, "" for the package. goes?: whether one of them does.
          [without-relationships (-> pkg? string? (-> x? any/c) pkg?)]))

(define (without-leftovers d)
  (define main (docx-main d))
  ;; with what stands beside the body, such as the picture behind all pages
  (define tree (append (filter (lambda (e) (not (and (x? e) (eq? (x-name e) 'w:body)))) (x-kids (xdoc-root (docx-xdoc d)))) (blocks->x (docx-body d))))
  (define p (for/fold ([p (docx-pkg d)]) ([kind (in-list '(("footnotes" w:footnote w:footnoteReference) ("endnotes" w:endnote w:endnoteReference)))]) (without-unused-notes p main tree kind)))
  (define after (without-unreachable (without-old-summaries (without-unused-relationships p main tree))))
  (if (eq? after (docx-pkg d)) d (struct-copy docx d [pkg after])))

(define (any-in tree good?) (let any ([e tree]) (cond [(x? e) (or (good? e) (ormap any (x-kids e)))] [(list? e) (ormap any e)] [else #f])))
(define (with-root p name xd root) (package-set p name (struct-copy xdoc xd [root root])))

;; ---- notes -------------------------------------------------------------------------------------------

(define (without-unused-notes p main tree kind)
  (define-values (relationship element mark) (apply values kind))
  (define r (findf (lambda (r) (string-suffix? (or (rel-type r) "") (string-append "/" relationship))) (part-rels p main)))
  (define name (and r (resolve-target main (rel-target r))))
  (define xd (and name (package-xdoc p name)))
  (define used (make-hash))
  (when xd (any-in tree (lambda (e) (when (eq? (x-name e) mark) (hash-set! used (x-attr e 'w:id) #t)) #f)))
  ;; those with a type are the lines above the notes, and no person's
  (define (unused? e) (and (x? e) (eq? (x-name e) element) (not (x-attr e 'w:type)) (not (hash-ref used (x-attr e 'w:id) #f))))
  (define root (and xd (xdoc-root xd)))
  (if (and root (ormap unused? (x-kids root)))
      (with-root p name xd (struct-copy x root [kids (filter (lambda (e) (not (unused? e))) (x-kids root))]))
      p))

;; ---- relationships ------------------------------------------------------------------------------------

;; The kinds that something in the part itself names. Others, such as that of the styles, hold without a name.
(define named-kinds
  '("hyperlink" "image" "oleObject" "package" "control" "chart" "chartEx" "diagramData" "diagramLayout" "diagramQuickStyle" "diagramColors" "diagramDrawing" "video" "audio" "media"
    "header" "footer" "aFChunk" "subDocument" "ink" "customXml/ink" "slicer" "frame"))
(define (named-kind? r) (member (last (string-split (or (rel-type r) "") "/" #:trim? #f)) named-kinds))

(define (without-unused-relationships p main tree)
  (for/fold ([p p]) ([name (in-list (package-names p))] #:when (and (regexp-match? #rx"[.]xml$" name) (package-ref p (rels-name name))))
    (define candidates (filter named-kind? (part-rels p name)))
    (define named (make-hash))
    (unless (null? candidates)
      ;; any attribute with such a value counts, whatever its name
      (any-in (if (string-ci=? name main) tree (xdoc-root (package-xdoc p name))) (lambda (e) (for ([a (in-list (x-attrs e))]) (hash-set! named (cdr a) #t)) #f)))
    (define unused (filter (lambda (id) (not (hash-ref named id #f))) (map rel-id candidates)))
    (if (null? unused) p (without-relationships p name (lambda (e) (member (x-attr e 'Id) unused))))))
(define (without-relationships p name goes?)
  (define rels (if (string=? name "") "_rels/.rels" (rels-name name)))
  (define xd (package-xdoc p rels))
  (define root (and xd (xdoc-root xd)))
  (define (goes-here? e) (and (x? e) (goes? e) #t))
  (if (and root (ormap goes-here? (x-kids root)))
      (with-root p rels xd (struct-copy x root [kids (filter (lambda (e) (not (goes-here? e))) (x-kids root))]))
      p))

;; ---- what other programs wrote of the document as it was ---------------------------------------------------

;; A picture of the first page, and the headings, which Word lists among the properties of a file. Word makes both again.
(define (without-old-summaries p)
  (define (of-kind end) (findf (lambda (r) (string-suffix? (or (rel-type r) "") end)) (part-rels p "")))
  (define picture (of-kind "/metadata/thumbnail"))
  (define p1 (if picture (without-relationships p "" (lambda (e) (equal? (x-attr e 'Id) (rel-id picture)))) p))
  (define properties (of-kind "/extended-properties"))
  (define name (and properties (resolve-target "" (rel-target properties))))
  (define xd (and name (package-xdoc p1 name)))
  (define (lists-titles? e) (and (x? e) (memq (x-name e) '(HeadingPairs TitlesOfParts)) #t))
  (if (and xd (ormap lists-titles? (x-kids (xdoc-root xd))))
      (with-root p1 name xd (struct-copy x (xdoc-root xd) [kids (filter (lambda (e) (not (lists-titles? e))) (x-kids (xdoc-root xd)))]))
      p1))

;; ---- parts ---------------------------------------------------------------------------------------------------

(define (without-unreachable p)
  (define by-name (for/hash ([name (in-list (package-names p))]) (values (string-downcase name) name)))
  (define reached (make-hash))
  (let reach! ([name ""])
    (define rels (hash-ref by-name (string-downcase (if (string=? name "") "_rels/.rels" (rels-name name))) #f))
    (when rels
      (hash-set! reached rels #t)
      (for ([r (in-list (part-rels p name))] #:unless (equal? (rel-mode r) "External"))
        ;; a target can be written with %20 for a space, and with a place in the part behind a #
        (define target (regexp-replace #rx"#.*$" (or (rel-target r) "") ""))
        (for ([t (in-list (remove-duplicates (list target (decoded target))))])
          (define its (hash-ref by-name (string-downcase (resolve-target name t)) #f))
          (when (and its (not (hash-ref reached its #f)))
            (hash-set! reached its #t)
            (reach! its))))))
  (define gone (filter (lambda (name) (not (or (hash-ref reached name #f) (string-ci=? name "[Content_Types].xml")))) (package-names p)))
  (cond
    [(null? gone) p]
    [else
     (define left (for/fold ([p p]) ([name (in-list gone)]) (package-without p name)))
     (define types (package-xdoc left "[Content_Types].xml"))
     (define (of-gone? e)
       (and (x? e) (eq? (x-name e) 'Override) (member (string-trim (or (x-attr e 'PartName) "") "/" #:right? #f) gone string-ci=?)))
     (if (and types (ormap of-gone? (x-kids (xdoc-root types))))
         (with-root left "[Content_Types].xml" types (struct-copy x (xdoc-root types) [kids (filter (lambda (e) (not (of-gone? e))) (x-kids (xdoc-root types)))]))
         left)]))
(define (decoded s)
  (bytes->string/utf-8 (regexp-replace* #rx#"%([0-9a-fA-F][0-9a-fA-F])" (string->bytes/utf-8 s) (lambda (_all hex) (bytes (string->number (bytes->string/latin-1 hex) 16)))) #\?))
