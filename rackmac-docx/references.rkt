#lang racket/base
;; Cross-references made and brought up to date (docs/WORD-PROCESSOR.md), in the document itself. Places are those of the text that text.rkt gives. A reference is
;; what Word makes: a hidden bookmark round the paragraph that is meant, and a REF field with its number, or with its words when it has none.
(require racket/contract/base racket/list racket/string
         "fields.rkt" "model.rkt" "revision-changes.rkt" "text.rkt" "xml.rkt" (submod "ops.rkt" internals) (only-in "ops.rkt" accept call-with-id-source edit-state-docx make-edit-state reject))
(define track/c (or/c #f (list/c string? string?)))         ; whose tracked change it is, and when; #f for none
(provide track/c
         (contract-out
          ;; at: where it goes. target: the place of the break of the paragraph that is meant.
          [with-reference (-> docx? exact-nonnegative-integer? exact-nonnegative-integer? track/c docx?)]
          ;; -> the document, how many references were changed, and how many are to places that are gone, or could not be checked or changed
          [with-references-updated (-> docx? track/c (values docx? exact-nonnegative-integer? exact-nonnegative-integer?))]
          ;; The references that say something else than they would now, (list from to words) each, and #f for the words where what they are to is gone.
          [old-references (-> docx? (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? (or/c string? #f))))]
          ;; The changes in these stretches of the text, (from . to) each and each in one paragraph, made final or taken back. For those that are in a field.
          [with-changes-answered (-> docx? (listof (cons/c exact-nonnegative-integer? exact-nonnegative-integer?)) boolean? docx?)]
          ;; for the other modules that put something at a place of the text
          [place-in (-> docx? exact-nonnegative-integer? (cons/c string? exact-nonnegative-integer?))]
          [put-in (-> docx? (cons/c string? exact-nonnegative-integer?) (-> (or/c #f x?) list?) track/c docx?)]
          [field-runs (->* (string? string? (or/c #f x?)) (#:dirty? boolean?) list?)]
          [with-bookmark (-> docx? string? string? (values docx? string?))]))

(define (cannot why) (raise-user-error why))

;; The paragraph that a place of the text is in, by its id, and how far into it.
(define (place-in d at)
  (define t (docx->text d))
  (define said (for/fold ([h (hasheqv)]) ([s (in-list (word-text-settings t))] #:when (memq (third s) '(word-paragraph word-break)) [i (in-range (first s) (second s))])
                 (hash-set h i (cons (cons (third s) (fourth s)) (hash-ref h i '())))))
  (define (of i key) (let ([p (assq key (hash-ref said i '()))]) (and p (cdr p))))
  (define breaks (for/list ([c (in-string (word-text-string t))] [i (in-naturals)] #:when (and (char=? c #\newline) (not (eq? (of i 'word-break) 'line)))) i))
  (define end (findf (lambda (b) (>= b at)) breaks))
  (define id (and end (of end 'word-paragraph)))
  (unless id (cannot "That part of the document cannot be changed here."))
  (define before (filter (lambda (b) (< b end)) breaks))
  (cons id (- at (if (null? before) 0 (add1 (last before))))))

;; The runs that `make` gives for the look of the letters there, put in at this place, which is in no field.
(define (put-in d place make track)
  (docx-with-body d
    (replace-paragraphs (docx-body d)
      (hash (car place)
            (lambda (p)
              (define-values (left right _split?) (cut-kids (apart (para-kids p) (cdr place)) '() (cdr place)))
              (define beside (or (deep-last-run left) (deep-first-run right)))
              (define runs (make (and beside (strip-rpr-change (run-rpr beside)))))
              (struct-copy para p [kids (append left (if track (list (rev 'ins (attributes track) runs)) runs) right)]))))))

(define (field-runs code result rpr #:dirty? [dirty? #f])
  (define (part . items) (run '() rpr items))
  (define (mark type . more) (x 'w:fldChar (cons (cons 'w:fldCharType type) more) '()))
  (list (part (if dirty? (mark "begin" '(w:dirty . "true")) (mark "begin")))
        (part (x 'w:instrText '((xml:space . "preserve")) (list (string-append " " code " "))))
        (part (mark "separate"))
        (part (mk-t result))
        (part (mark "end"))))

;; A bookmark round all of a paragraph, whose name begins like this: the one that it has, or a new one.
(define (with-bookmark d id prefix)
  (define starts
    (let scan ([e (map block->x (docx-body d))])
      (append* (for/list ([k (in-list e)] #:when (x? k)) (if (eq? (x-name k) 'w:bookmarkStart) (list (x-attr k 'w:name "")) (scan (x-kids k)))))))
  (define (marks? k name) (and (x? k) (eq? (x-name k) name)))
  (define p (findf (lambda (p) (equal? (para-id p) id)) (all-paragraphs (docx-body d))))
  (define (nothing? kids) (zero? (for/sum ([u (in-list (measure-kids kids '()))]) (unit-w u))))
  (define its
    (for/first ([k (in-list (para-kids p))]
                #:when (and (marks? k 'w:bookmarkStart) (string-prefix? (x-attr k 'w:name "") prefix)
                            (nothing? (takef (para-kids p) (lambda (o) (not (eq? o k)))))
                            (let ([after (memf (lambda (o) (and (marks? o 'w:bookmarkEnd) (equal? (x-attr o 'w:id) (x-attr k 'w:id)))) (para-kids p))]) (and after (nothing? after)))))
      (x-attr k 'w:name)))
  (cond
    [its (values d its)]
    [else
     (define numbers (filter values (for/list ([n (in-list starts)] #:when (string-prefix? n prefix)) (string->number (substring n (string-length prefix))))))
     (define name (format "~a~a" prefix (add1 (apply max 200000000 (filter exact-integer? numbers)))))
     (define number (number->string (next-id!)))
     (define body
       (replace-paragraphs (docx-body d)
         (hash id (lambda (p) (struct-copy para p [kids (append (list (x 'w:bookmarkStart (list (cons 'w:id number) (cons 'w:name name)) '())) (para-kids p)
                                                                (list (x 'w:bookmarkEnd (list (cons 'w:id number)) '())))])))))
     (values (docx-with-body d body) name)]))

(define (with-reference d at target track)
  (call-with-id-source d
    (lambda ()
      (define-values (here there) (values (place-in d at) (place-in d target)))
      (define number (hash-ref (paragraph-references d) (car there) #f))
      (define words (para-text (findf (lambda (p) (equal? (para-id p) (car there))) (all-paragraphs (docx-body d)))))
      (define said (or number (string-normalize-spaces words)))
      (when (string=? (string-normalize-spaces words) "") (cannot "There are no words in this paragraph for a reference to be to."))
      (define-values (marked name) (with-bookmark d (car there) "_Ref"))
      (put-in marked here (lambda (rpr) (field-runs (string-append "REF " name (if number " \\w \\h" " \\h")) said rpr)) track))))

(define (with-changes-answered d stretches accept?)
  (define places (for/list ([s (in-list stretches)]) (cons (place-in d (car s)) (place-in d (cdr s)))))
  (for/fold ([d d]) ([p (in-list (reverse places))])
    (define-values (st _changes) ((if accept? accept reject) (make-edit-state d) p))
    (edit-state-docx st)))

(define (with-references-updated d track)
  (define-values (new updated left) (update-fields d #:track (and track (cons (first track) (second track)))))
  (values new (length updated) (+ (length left) (count (lambda (f) (and (equal? (field-type f) "REF") (memq (field-status f) '(missing-target not-checked)))) (docx-fields d)))))

(define (old-references d)
  (define old (filter (lambda (f) (and (memq (field-status f) '(stale missing-target)) (field-within f))) (docx-fields d)))
  (define paragraphs (if (null? old) (hash) (for/hash ([p (in-list (all-paragraphs (docx-body d)))]) (values (para-id p) p))))
  (define starts (if (null? old) (hash) (paragraph-starts (docx->text d))))
  (for*/list ([f (in-list old)]
              [start (in-value (hash-ref starts (field-para-id f) #f))] #:when start
              [widths (in-value (map unit-w (measure-kids (para-kids (hash-ref paragraphs (field-para-id f))) '())))]
              [from (in-value (+ start (apply + (take widths (car (field-within f))))))]
              [to (in-value (+ start (apply + (take widths (cdr (field-within f))))))]
              #:when (< from to))
    (list from to (and (eq? (field-status f) 'stale) (field-expected f)))))
;; Where each paragraph begins in the text, by its id.
(define (paragraph-starts t)
  (define settings (word-text-settings t))
  (define (places key) (for*/hasheqv ([s (in-list settings)] #:when (eq? (third s) key) [i (in-range (first s) (second s))]) (values i (fourth s))))
  (define-values (ids inner) (values (places 'word-paragraph) (places 'word-break)))
  (for/fold ([starts (hash)] [from 0] #:result starts) ([c (in-string (word-text-string t))] [i (in-naturals)]
                                                        #:when (and (char=? c #\newline) (not (eq? (hash-ref inner i #f) 'line))))
    (define id (hash-ref ids i #f))
    (values (if id (hash-set starts id from) starts) (add1 i))))
