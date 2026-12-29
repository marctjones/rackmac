#lang rackmac/part
;; The headers, footers and footnotes of a .docx document as texts that are edited where they stand on the page (rackmac #1025). A place is what rackmac/shell calls it:
;; (cons 'edge name) for a header or a footer, by the name of its part in the file, and (cons 'foot name) for a footnote.
;;
;; What was typed in one stays in the document until it is saved: the text of a footnote on its mark, as 'word-note, and those of the headers and footers on the last break, as 'word-edges
;; (rackmac-shell/word-pages.rkt). Sections that share a header share it here too. So Undo, saving and the recovery copies have them, and typing in one is a change of the document.
(require racket/list racket/string rackmac/docx rackmac/documents rackmac/shell rackmac/text "look.rkt" "tracked.rkt" "typing.rkt")
(provide margin-document margin-change margin-typing feet-now edges-edited?)

;; The text there as a document by itself, with what is said of all of the document, such as that changes are tracked; #f when it is gone.
(define (margin-document document place)
  (define its (case (car place) [(edge) (edge-named document (cdr place))] [(foot) (let ([at (mark-of document (cdr place))]) (and at (note-at document at "")))] [else #f]))
  (define n (if its (rope-length (document-text its)) 0))
  (define of-all (filter (lambda (p) (memq (car p) '(word-tracking word-other-format only-to-read author-restriction))) (hash->list (last-said document))))
  (cond [(or (not its) (zero? n)) #f]
        [(null? of-all) its]
        [else (changed its (text-change its '() #:set (for/list ([p (in-list of-all)]) (list 0 n (car p) (cdr p)))))]))
(define (last-said document) (property-set-at (document-properties document) (sub1 (rope-length (document-text document)))))
(define (changed document change) (let-values ([(new _back) (change-apply change document)]) new))
(define (edges-edited? document) (let ([edges (hash-ref (last-said document) 'word-edges #f)]) (and edges (not (hash-empty? edges)))))

(define (edge-named document name)
  (define look (pages-in document))
  (for*/first ([its (in-list (if look (cons look (hash-values (paper-look-sections look))) '()))] [e (in-list (paper-look-edges its))] #:when (equal? (page-edge-name e) name))
    (page-edge-text e)))

;; ---- footnotes --------------------------------------------------------------------------------------------

;; Where the mark of the last one was that was looked for: what is typed in a note does not move it, and looking through a long document takes a while.
(define last-mark '(#f . 0))
(define (mark-of document name)
  (define properties (document-properties document))
  (define (here? at) (and (< at (rope-length (document-text document))) (equal? (hash-ref (property-set-at properties at) 'foot #f) name)))
  (cond [(and (equal? (car last-mark) name) (here? (cdr last-mark))) (cdr last-mark)]
        [else
         (define at (for/first ([p (in-list (property-set->list properties))] #:when (and (eq? (third p) 'foot) (equal? (fourth p) name))) (first p)))
         (when at (set! last-mark (cons name at)))
         at]))
(define (note-at document at label)
  (define said (property-set-at (document-properties document) at))
  (define text (hash-ref said 'word-note #f))
  (and text (noted text label (hash-ref said 'word-file #f))))

;; The notes that are at the foot of the pages. found: those of a moment ago (feet in look.rkt), which come some time after a change. The one that was edited last shows at once.
(define (feet-now document found)
  (define name (car last-mark))
  (define before (and name (hash-ref found name #f)))
  (define at (and before (mark-of document name)))
  (if at (hash-set found name (or (note-at document at (label-in before)) before)) found))
(define (label-in note)
  (or (for/first ([p (in-list (property-set->list (document-properties note)))] #:when (its-mark? p)) (third (fourth p))) ""))
(define (its-mark? p) (and (eq? (third p) 'word-object) (eq? (first (fourth p)) 'note-mark)))

;; ---- changes ----------------------------------------------------------------------------------------------

;; The change of the document that this one of the text at a place is.
(define (margin-change document place change)
  (define new (changed (margin-document document place) change))
  (define text
    (cons (string->immutable-string (rope->string (document-text new)))
          (for/list ([p (in-list (property-set->list (document-properties new)))] #:unless (memq (third p) '(word-file word-tracking word-other-format only-to-read author-restriction)))
            (if (its-mark? p) (list (first p) (second p) 'word-object (list 'note-mark (second (fourth p)) #f)) p))))
  (case (car place)
    [(edge)
     (define edges (hash-set (hash-ref (last-said document) 'word-edges (hash)) (cdr place) text))
     (define n (rope-length (document-text document)))
     (text-change document '() #:set (list (list (sub1 n) n 'word-edges edges)))]
    [else
     (define at (mark-of document (cdr place)))
     (define mark (hash-ref (property-set-at (document-properties document) at) 'word-object))
     (define words (string-trim (string-replace (car text) "\uFFFC" "")))
     ;; the panel Comments has the words of the mark
     (define its (list (first mark) (second mark) (list (first (third mark)) (string->immutable-string words))))
     (text-change document '() #:set (list (list at (add1 at) 'word-note text) (list at (add1 at) 'word-object its)))]))

;; What was typed there, as the text itself would take it (typing.rkt). The number of a note stays.
(define (margin-typing record place edits note)
  (define document (document-record-value record))
  (define its (margin-document document place))
  (define change (and its (allowed-change (text-change its (append-map (beside-marks its) edits)) note its)))
  (and (document-change? change)
       (or (pair? (document-change-edits change)) (pair? (document-change-sets change)))
       (margin-change document place change)))
(define ((beside-marks document) edit)
  (define-values (from to string) (values (first edit) (second edit) (third edit)))
  (define mark (for/first ([p (in-list (property-set-in (document-properties document) from to))] #:when (its-mark? p)) p))
  (cond [(or (not mark) (= from to)) (list edit)]
        [else (filter (lambda (e) (or (< (first e) (second e)) (not (string=? (third e) ""))))
                      (list (list from (max from (first mark)) "") (list (min to (second mark)) to string)))]))
