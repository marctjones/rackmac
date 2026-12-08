#lang racket/base
;; Track mode for formatting (docs/RICH-DOCUMENTS-DESIGN.md §3.3 rule 6; rd-surface-edit, #449):
;; a run property written in track mode keeps the run's previous properties in a w:rPrChange; a paragraph
;; property (alignment, indents, spacing, style, numbering) keeps the previous w:pPr in a w:pPrChange.
;; Accepting drops the record and rejecting puts the old properties back (revisions.rkt). A run or
;; paragraph that already carries a record by the same author keeps it, so the first state is the one
;; rejecting restores; one by another author is replaced by ours (a w:rPrChange cannot nest).
;; `format-handlers` is merged into track.rkt's table; the toggle itself is rd-track's (#497).
(require racket/list "xml.rkt" "model.rkt" (submod "ops.rkt" internals)
         (only-in "ops.rkt" edit-state edit-state-docx no-changes changes-changed))
(provide format-handlers)

(define (format-handlers who)       ; who: thunk -> author name
  (define (stamp) (list (cons 'w:id (number->string (next-id!))) (cons 'w:author (who)) (cons 'w:date (now-string))))
  (hash 'set-run-property (lambda (st range name value) (track-run-property st range name value (who) stamp))
        'set-paragraph-property (lambda (st target name value) (track-paragraph-op st plain-set-paragraph-property stamp (who) target name value))
        'apply-style (lambda (st target id)
                       (if (and (pair? target) (loc? (car target)))
                           (track-run-property st target 'w:rStyle id (who) stamp)
                           (track-paragraph-op st plain-set-paragraph-property stamp (who) target 'w:pStyle id)))
        'set-list-level (lambda (st target num-id level) (track-paragraph-op st plain-set-list-level stamp (who) target num-id level))))

;; ---- runs ----------------------------------------------------------------------------------------

(define (without-change el change-name)
  (and el (struct-copy x el [kids (filter (lambda (k) (not (and (x? k) (eq? (x-name k) change-name)))) (x-kids el))])))

(define (track-run-property st range name value me stamp)
  (define d (edit-state-docx st))
  (define table
    (for/hash ([pc (in-list (range-pieces d range))])
      (define s (cadr pc))
      (define e (caddr pc))
      (values (para-id (car pc))
              (lambda (p)
                (if (< s e)
                    (struct-copy para p [kids (map-runs-in-kids (para-kids p) '() s e (lambda (r) (track-run r name value me stamp)))])
                    p)))))
  (commit-docx st (with-body d (replace-paragraphs (docx-body d) table))))

(define (track-run r name value me stamp)
  (define rpr (run-rpr r))
  (define base (without-change rpr 'w:rPrChange))
  (define base* (and base (pair? (x-kids base)) base))
  (define new (set-rpr-property base* name value))
  (cond
    [(equal? new base*) r]
    [else
     (define old (and rpr (x-kid rpr 'w:rPrChange)))
     (define record
       (if (and old (equal? (x-attr old 'w:author) me))
           old
           (x 'w:rPrChange (stamp) (list (or (and base* (x 'w:rPr (x-attrs base*) (x-kids base*))) (x 'w:rPr '() '()))))))
     (define with-record (x 'w:rPr (if new (x-attrs new) '()) (append (if new (x-kids new) '()) (list record))))
     (struct-copy run r [rpr with-record])]))

;; ---- paragraphs ----------------------------------------------------------------------------------

(define (props-of ppr) (if ppr (filter (lambda (k) (not (and (x? k) (memq (x-name k) '(w:rPr w:sectPr w:pPrChange))))) (x-kids ppr)) '()))

;; Runs the plain operation, then records on every paragraph it changed what its properties were.
(define (track-paragraph-op st plain stamp me . args)
  (define d1 (edit-state-docx st))
  (define-values (st2 ch) (apply plain st args))
  (define d2 (edit-state-docx st2))
  (define old-by-id (for/hash ([p (in-list (all-paragraphs (docx-body d1)))] #:when (para-id p)) (values (para-id p) p)))
  (define table
    (for/hash ([id (in-list (changes-changed ch))] #:when (hash-ref old-by-id id #f))
      (define old-p (hash-ref old-by-id id))
      (values id
              (lambda (p2)
                (define ppr2 (para-ppr p2))
                (define was (and (para-ppr old-p) (x-kid (para-ppr old-p) 'w:pPrChange)))
                (cond
                  [(equal? (props-of ppr2) (props-of (para-ppr old-p))) p2]
                  [else
                   (define record
                     (if (and was (equal? (x-attr was 'w:author) me))
                         was
                         (x 'w:pPrChange (stamp) (list (x 'w:pPr '() (props-of (para-ppr old-p)))))))
                   (define stripped (without-change ppr2 'w:pPrChange))
                   (struct-copy para p2 [ppr (struct-copy x stripped [kids (ordered-insert (x-kids stripped) record ppr-order)])])])))))
  (commit-docx st (with-body d2 (replace-paragraphs (docx-body d2) table))))
