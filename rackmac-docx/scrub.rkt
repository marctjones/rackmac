#lang racket/base
;; The copy of a document that goes to somebody else (#440): without what is only for the people who wrote it, and with words for the person on what went and what
;; is still in it. The document itself is never changed.
(require racket/contract/base racket/list racket/string
         (only-in "comment-ops.rkt" plain-delete-comment) (only-in "comments.rkt" comment-id docx-comments) (only-in "ops.rkt" edit-state-docx make-edit-state)
         "leftovers.rkt" "model.rkt" "package.rkt" "revisions.rkt" "xml.rkt")
(provide (contract-out
          ;; All tracked changes made final or taken back, in headers, footers, notes, comments and text boxes too. Cells that are inserted or deleted by themselves stay so.
          [with-all-answered (-> docx? (or/c 'accept 'reject) docx?)]
          [changes-in? (-> docx? boolean?)]          ; whether anything tracked is in any part of the file, also what shows no words
          ;; changes: what becomes of the tracked ones, in headers and notes too. -> the document, what is no longer in it, and what still is and may matter
          ;; to somebody else. Each is a part of a sentence.
          [docx-to-send (->* (docx?) (#:changes (or/c 'accept 'reject 'keep) #:comments? boolean?) (values docx? (listof string?) (listof string?)))]))

(define (count-of n one many) (format "~a ~a" n (if (= n 1) one many)))
(define (local-name e) (last (string-split (symbol->string (x-name e)) ":" #:trim? #f)))
(define (relationship? r . kinds) (and (member (last (string-split (or (rel-type r) "") "/" #:trim? #f)) kinds) #t))
;; Of an XML part its outermost element, or #f: another program may have put one in that cannot be read.
(define (root-of p name)
  (define xd (and (regexp-match? #rx"[.]xml$" name) (with-handlers ([exn:fail:user? (lambda (_e) #f)]) (package-xdoc p name))))
  (and xd (xdoc-root xd)))
;; The part of a kind that a part refers to, when the file has it.
(define (part-of p from kind)
  (for*/first ([r (in-list (part-rels p from))] #:when (relationship? r kind) [name (in-value (resolve-target from (rel-target r)))] #:when (package-ref p name)) name))
(define (any? tree good?) (let look ([e tree]) (and (x? e) (or (good? e) (ormap look (x-kids e))))))
(define (with-root p name change)
  (define xd (package-xdoc p name))
  (define new (change (xdoc-root xd)))
  (if (eq? new (xdoc-root xd)) p (package-set p name (struct-copy xdoc xd [root new]))))
;; The same element when nothing in it changed. change: an element whose kids are done -> an element, or #f for none.
(define (mapped e change)
  (define kids (filter values (map (lambda (k) (if (x? k) (mapped k change) k)) (x-kids e))))
  (change (if (and (= (length kids) (length (x-kids e))) (andmap eq? kids (x-kids e))) e (struct-copy x e [kids kids]))))

(define (docx-to-send d0 #:changes [changes 'accept] #:comments? [comments? #f])
  (define d (if (eq? changes 'keep) d0 (with-all-answered d0 changes)))
  (define main (docx-main d))
  (define p0 (docx->package d))
  ;; what Word wrote: the body, notes, headers, styles, settings and the like
  (define (written-in p) (for*/list ([name (in-list (package-names p0))] [root (in-value (root-of p0 name))] #:when (and root (string-prefix? (symbol->string (x-name root)) "w:"))) name))
  (define written (written-in p0))
  (define comments (let ([name (part-of p0 main "comments")]) (if name (length (x-kids-named (xdoc-root (package-xdoc p0 name)) 'w:comment)) 0)))
  (define names (let ([p (docx->package d0)]) (names-in p (written-in p))))   ; with those of the changes that were just answered
  (define dates?
    (for/or ([name (in-list written)])
      (any? (root-of p0 name) (lambda (e) (and (ormap date? (x-attrs e)) (or comments? (not (eq? (x-name e) 'w:comment))))))))
  (define template? (and (settings-relationship p0 main "attachedTemplate") #t))
  (define p1 (for/fold ([p p0]) ([name (in-list written)]) (with-root p name (lambda (root) (mapped root (private-gone comments?))))))
  (define p2 (without-relationships p1 main (lambda (e) (apply gone-kind? e (append '("people" "commentsIds" "commentsExtensible") (if comments? '() '("comments" "commentsExtended")))))))
  (define settings (part-of p2 main "settings"))
  (define p3 (if (and settings (pair? (part-rels p2 settings))) (without-relationships p2 settings (lambda (e) (gone-kind? e "attachedTemplate" "mailMergeSource" "mailMergeHeaderSource"))) p2))
  (define signed? (ormap (lambda (r) (relationship? r "origin")) (part-rels p3 "")))
  (define p4 (if signed? (without-relationships p3 "" (lambda (e) (gone-kind? e "origin"))) p3))
  (define-values (p5 properties?) (without-properties p4))
  (define new (without-leftovers (open-docx p5)))
  (values new
          (filter values
                  (list (and (not (eq? changes 'keep)) (changes-in? d0) (not (changes-in? new)) (if (eq? changes 'accept) "the tracked changes, which are accepted" "the tracked changes, which are rejected"))
                        (and (not comments?) (positive? comments) (count-of comments "comment" "comments"))
                        (and (pair? names) (format "the ~a of ~a" (if (null? (rest names)) "name" "names") (string-join names ", ")))
                        (and dates? "when the changes and comments were made")
                        (and properties? "the author, the company and other properties")
                        (and template? "where its template is kept")
                        (and signed? "the digital signature, which is only good for the document itself")))
          (still-in new changes comments?)))

;; ---- what goes ---------------------------------------------------------------------------------------

(define (with-all-answered d answer)
  (define columns (docx-with-body d (with-columns-answered (docx-body d) (eq? answer 'accept))))
  (define-values (resolved _left) (resolve-docx columns (lambda (kind _attributes) (if (eq? kind 'cell) #f answer))))
  (define new (open-docx (docx->package resolved #:force? #t)))
  ;; a comment whose words went goes too
  (define gone (let ([left (commented new)]) (filter (lambda (id) (not (member id left))) (commented d))))
  (for/fold ([new new]) ([id (in-list gone)] #:when (member id (map comment-id (docx-comments new))))   ; answers go with what they answer
    (define-values (st _changes) (plain-delete-comment (make-edit-state new) id))
    (edit-state-docx st)))
;; The ids of the comments that have a mark in the document.
(define (commented d)
  (let look ([e (xdoc-root (package-xdoc (docx->package d) (docx-main d)))] [ids '()])
    (cond [(not (x? e)) ids]
          [(eq? (x-name e) 'w:commentReference) (cons (x-attr e 'w:id) ids)]
          [else (for/fold ([ids ids]) ([k (in-list (x-kids e))]) (look k ids))])))

(define change-names '(w:customXmlInsRangeStart w:customXmlDelRangeStart w:customXmlMoveFromRangeStart w:customXmlMoveToRangeStart w:ins w:del w:moveFrom w:moveTo w:cellIns w:cellDel w:cellMerge w:numberingChange))
(define (change? e) (and (or (memq (x-name e) change-names) (regexp-match? #rx"^w:.*PrChange$" (symbol->string (x-name e)))) #t))

(define (changes-in? d)
  (define p (docx->package d))
  (for*/or ([name (in-list (package-names p))] [root (in-value (root-of p name))]) (and root (any? root change?))))

(define (names-in p written)
  (define found
    (for/fold ([found '()]) ([name (in-list written)])
      (let look ([e (xdoc-root (package-xdoc p name))] [found found])
        (cond [(not (x? e)) found]
              [else (define its (x-attr e 'w:author))
                    (for/fold ([found (if its (cons its found) found)]) ([k (in-list (x-kids e))]) (look k found))]))))
  (sort (filter (lambda (n) (not (member n '("" "Author")))) (remove-duplicates (map string-trim found))) string<?))

(define comment-marks '(w:commentRangeStart w:commentRangeEnd w:commentReference))
;; Of a change or a comment, when it was made. The format can do without.
(define (date? a) (and (or (eq? (car a) 'w:date) (regexp-match? #rx":dateUtc$" (symbol->string (car a)))) #t))
;; Session numbers say which parts were written at one sitting, and ids which files come from one.
(define only-for-the-writers '(w:rsid w:rsids w14:docId w15:docId w:attachedTemplate w:mailMerge))
(define ((private-gone comments?) e)
  (define (mark? k) (and (x? k) (memq (x-name k) comment-marks) #t))
  (define attributes
    (for/list ([a (in-list (x-attrs e))] #:unless (or (regexp-match? #rx"^w:rsid" (symbol->string (car a))) (date? a)))
      (case (car a) [(w:author) '(w:author . "Author")] [(w:initials) '(w:initials . "A")] [else a])))
  (cond
    [(memq (x-name e) only-for-the-writers) #f]
    [(and (not comments?) (memq (x-name e) '(w:commentRangeStart w:commentRangeEnd))) #f]
    ;; the run of a comment's mark has nothing else in it but how the mark looks
    [(and (not comments?) (ormap mark? (x-kids e)))
     (define left (filter (lambda (k) (not (mark? k))) (x-kids e)))
     (and (not (andmap (lambda (k) (and (x? k) (eq? (x-name k) 'w:rPr))) left)) (struct-copy x e [attrs attributes] [kids left]))]
    [(equal? attributes (x-attrs e)) e]
    [else (struct-copy x e [attrs attributes])]))

(define (gone-kind? e . kinds) (and (member (last (string-split (or (x-attr e 'Type) "") "/" #:trim? #f)) kinds) #t))
(define (settings-relationship p main kind)
  (define settings (part-of p main "settings"))
  (and settings (findf (lambda (r) (relationship? r kind)) (part-rels p settings))))

;; The title and the subject stay: they are of the document, and not of who wrote it.
(define private-properties
  '("creator" "lastModifiedBy" "created" "modified" "lastPrinted" "revision" "keywords" "description" "category" "contentStatus" "Company" "Manager" "Template" "TotalTime" "HyperlinkBase"))
(define (without-properties p)
  (define any-gone? #f)
  (define (goes? k)
    (define its? (and (x? k) (member (local-name k) private-properties) #t))
    (when (and its? (not (string=? (string-trim (x-text k)) ""))) (set! any-gone? #t))
    its?)
  (define new
    (for/fold ([p p]) ([kind (in-list '("core-properties" "extended-properties"))])
      (define name (part-of p "" kind))
      (if name
          (with-root p name (lambda (root) (let ([kids (filter (lambda (k) (not (goes? k))) (x-kids root))]) (if (= (length kids) (length (x-kids root))) root (struct-copy x root [kids kids])))))
          p)))
  (values new any-gone?))

;; ---- what stays --------------------------------------------------------------------------------------

(define (still-in d changes comments?)
  (define p (docx-pkg d))
  (define names (package-names p))
  (define roots (filter values (map (lambda (name) (root-of p name)) names)))
  (define (in-any? good?) (ormap (lambda (root) (any? root good?)) roots))
  (define (property kind local)
    (define name (part-of p "" kind))
    (define its (and name (findf (lambda (k) (string=? (local-name k) local)) (x-elements (xdoc-root (package-xdoc p name))))))
    (define words (and its (string-trim (x-text its))))
    (and words (not (string=? words "")) words))
  (define custom (let ([name (part-of p "" "custom-properties")]) (if name (filter values (map (lambda (e) (x-attr e 'name)) (x-elements (xdoc-root (package-xdoc p name))))) '())))
  (define embedded (length (filter (lambda (n) (regexp-match? #rx"/embeddings/[^/]+$" n)) names)))
  (define photos (for/sum ([n (in-list names)] #:when (regexp-match? #rx"(?i:[.]jpe?g)$" n)) (if (regexp-match? #rx#"^\377\330.*Exif\0\0" (let ([b (package-ref p n)]) (subbytes b 0 (min 4096 (bytes-length b))))) 1 0)))
  (define files
    (for*/sum ([n (in-list names)] #:when (regexp-match? #rx"[.]rels$" n) [r (in-list (x-elements (xdoc-root (package-xdoc p n))))])
      (if (and (equal? (x-attr r 'TargetMode) "External") (regexp-match? #rx"^(?i:file:)|^[\\][\\]|^[A-Za-z]:[\\/]" (x-attr r 'Target ""))) 1 0)))
  (filter values
          (list (and (in-any? change?)
                     (case changes
                       [(keep) "the tracked changes, with the words that they delete"]
                       [(accept) "tracked changes that Rackmac cannot accept, such as of single cells in a table; it accepted the others"]
                       [else "tracked changes that Rackmac cannot reject, such as of single cells in a table; it rejected the others"]))
                (and comments? (in-any? (lambda (e) (eq? (x-name e) 'w:comment))) "the comments")
                (and (in-any? (lambda (e) (and (memq (x-name e) '(w:vanish w:webHidden)) (not (member (x-attr e 'w:val) '("0" "false" "off")))))) "hidden text")
                (let ([title (property "core-properties" "title")]) (and title (format "the title \u201C~a\u201D" title)))
                (let ([subject (property "core-properties" "subject")]) (and subject (format "the subject \u201C~a\u201D" subject)))
                (and (pair? custom) (format "~a, such as ~a" (count-of (length custom) "property that another program put in" "properties that other programs put in") (first custom)))
                ;; fields of a document store, or a cover page's address; the list of sources is the document's own
                (and (for/or ([n (in-list names)] #:when (regexp-match? #rx"^customXml/item[0-9]+[.]xml$" n))
                       (define root (root-of p n))
                       (and root (not (string=? (local-name root) "Sources")) (not (string=? (string-trim (x-text root)) ""))))
                     "data that other programs keep in it")
                (and (in-any? (lambda (e) (eq? (x-name e) 'w:docVar))) "values that a macro or a form keeps in it")
                (and (positive? embedded) (count-of embedded "file inside it, with all that is in that" "files inside it, with all that is in them"))
                (and (positive? photos) (count-of photos "photo that says how and maybe where it was taken" "photos that say how and maybe where they were taken"))
                (and (positive? files) (count-of files "link to a file on a computer, with the path" "links to files on a computer, with their paths")))))
