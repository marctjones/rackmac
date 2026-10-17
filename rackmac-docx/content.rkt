#lang racket/base
;; The content report: everything in a document that Rackmac does not show as editable text, so
;; that no one edits a document unaware of what it holds (docs/RICH-DOCUMENTS-DESIGN.md §2.4). The
;; view opens with a banner whenever the report has an item whose status is 'placeholder,
;; 'not-shown or 'hidden, and lists them with where they are; the file keeps all of them unchanged.
;; report.rkt adds the document's restrictions and prints it from the command line.
(require racket/list racket/string "xml.rkt" "package.rkt" "model.rkt" "projection.rkt" "objects.rkt" "numbering.rkt")
(provide (struct-out content-item) docx-content-report report-warnings content-item-message)

;; examples: up to five (location . detail), location a (block-id . offset) or #f.
(struct content-item (what label status count examples) #:transparent)

(define (docx-content-report d #:projection [pr (docx-projection d)] #:extra [extra '()])
  (define found (make-hash))              ; what -> (listof (location . detail)), newest first
  (define (add! what loc detail) (hash-update! found what (lambda (l) (cons (cons loc detail) l)) '()))
  ;; Placeholders, read-only stretches and hidden text in the paragraphs: the body's, and the
  ;; headers', footers' and notes' (a watermark is a drawing in a header).
  (let walk ([bs (append (projection-blocks pr)
                         (append* (map story-view-blocks (projection-stories pr)))
                         (append* (map note-view-blocks (projection-notes pr))))])
    (for ([b (in-list bs)])
      (cond
        [(para-view? b)
         (define t (para-view-text b))
         (for ([s (in-list (para-view-spans b))])
           (define o (span-object s))
           (when (and o (not (eq? (what-status (car o)) 'supported)))
             (add! (car o) (cons (para-view-id b) (span-start s)) (cdr o)))
           (when (and (hash-ref (span-props s) 'vanish #f) (not o))
             (add! 'hidden (cons (para-view-id b) (span-start s)) (snippet (substring t (span-start s) (span-end s))))))]
        [(table-view? b) (for* ([row (in-list (table-view-rows b))] [cell (in-list row)]) (walk (cell-view-blocks cell)))]
        [(island-view? b) (add! (car (island-view-what b)) #f (cdr (island-view-what b)))])))
  ;; Legacy text form fields show their result text, read-only.
  (for ([p (in-list (all-paragraphs (docx-body d)))])
    (let walk ([kids (para-kids p)])
      (for ([i (in-list kids)])
        (cond
          [(run? i) (for ([it (in-list (run-items i))]
                          #:when (and (x? it) (eq? (x-name it) 'w:fldChar) (equal? (x-attr it 'w:fldCharType) "begin")))
                      (define ff (x-kid it 'w:ffData))
                      (when (and ff (not (x-kid ff 'w:checkBox))) (add! 'form-field (cons (para-id p) 0) #f)))]
          [(rev? i) (walk (rev-kids i))]
          [(wrap? i) (walk (wrap-kids i))]))))
  ;; Headers and footers with text.
  (for ([r (in-list (part-rels (docx-pkg d) (docx-main d)))]
        #:when (regexp-match? #rx"/(header|footer)$" (or (rel-type r) "")))
    (define xd (package-xdoc (docx-pkg d) (resolve-target (docx-main d) (rel-target r))))
    (define t (and xd (snippet (text-in (xdoc-root xd)))))
    (when t (add! 'header-footer #f t)))
  ;; Page layout: several sections, landscape pages, columns.
  (define sects (append (for*/list ([p (in-list (all-paragraphs (docx-body d)))] [ppr (in-value (para-ppr p))]
                                    #:when (and ppr (x-kid ppr 'w:sectPr)))
                          (x-kid ppr 'w:sectPr))
                        (for/list ([b (in-list (docx-body d))] #:when (and (x? b) (eq? (x-name b) 'w:sectPr))) b)))
  (define landscape (for/sum ([s sects]) (let ([pg (x-kid s 'w:pgSz)]) (if (and pg (equal? (x-attr pg 'w:orient) "landscape")) 1 0))))
  (define columns (for/sum ([s sects]) (let ([c (x-kid s 'w:cols)]) (if (and c (> (or (string->number (or (x-attr c 'w:num) "1")) 1) 1)) 1 0))))
  (when (or (> (length sects) 1) (> landscape 0) (> columns 0))
    (add! 'layout #f (string-join (filter values (list (format "~a sections" (length sects))
                                                       (and (> landscape 0) (format "~a landscape" landscape))
                                                       (and (> columns 0) (format "columns in ~a" columns))))
                                  ", ")))
  ;; Revision kinds the core does not accept or reject.
  (let scan ([e (xdoc-root (docx-xdoc d))])
    (when (x? e)
      (when (memq (x-name e) '(w:cellIns w:cellDel w:cellMerge w:numberingChange)) (add! 'revision #f (symbol->string (x-name e))))
      (for-each scan (x-kids e))))
  (append
   (for/list ([(what l) (in-hash found)])
     (define all (reverse l))
     (content-item what (what-label what) (what-status what) (length all) (take all (min 5 (length all)))))
   extra))

;; What the banner lists: the items whose content a reader does not see as text.
(define (report-warnings items)
  (filter (lambda (i) (memq (content-item-status i) '(placeholder not-shown hidden restricted stale))) items))

(define (content-item-message i)
  (define n (content-item-count i))
  (define examples (filter values (map cdr (content-item-examples i))))
  (define label (if (= n 1) (content-item-label i) (format "~a (~a)" (content-item-label i) n)))
  (define shown (case (content-item-status i)
                  [(placeholder) "shown as a placeholder; not editable here"]
                  [(not-shown) "not shown here"]
                  [(hidden) "hidden text, shown only when hidden text is on"]
                  [(read-only) "shown, but not editable here"]
                  [(restricted) "a restriction on this document"]
                  [(stale) "its text may be out of date"]
                  [else "shown"]))
  (format "~a: ~a~a. Kept unchanged when saved." label shown
          (if (null? examples) "" (format " (~a)" (string-join (map (lambda (e) (format "~a" e)) examples) "; ")))))
