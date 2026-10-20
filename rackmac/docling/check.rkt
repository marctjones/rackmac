#lang racket/base
;; Check Conversion (docs/DOCLING-MODE-DESIGN.md §11.5, #517): the marks of likely conversion errors in
;; a Docling document's blocks. Pure. The file is the authority, so nothing here changes a document:
;; each mark names what it probably is and the fix the view offers (Paragraph Type, Join with Previous
;; Paragraph, Fix Accents, ...). The view shows the marks in Structure and steps through them.
;;
;; A mark is (mark index kind note fix): `index` the block's place in the list given, `kind` one of
;; `check-kinds`, `note` what a person is told, `fix` what the fix does: (list 'type label level),
;; '(join), '(accents), '(letter-spacing), '(use-orig), '(delete-picture-text picture-ref).
(require racket/list racket/string "json.rkt" "model.rkt")
(provide (struct-out mark) check-blocks check-kinds check-name fix-accents remove-letter-spacing
         accent-rx letter-spacing-rx)

(struct mark (index kind note fix) #:transparent)

(define check-kinds '(heading split no-title caption accents letter-spacing formula picture-text))

;; What each check is called in Settings.
(define (check-name k)
  (case k
    [(heading) "Bold lines that look like headings"]
    [(split) "Paragraphs split at a page or column break"]
    [(no-title) "A title read as a heading"]
    [(caption) "Captions read as text"]
    [(accents) "Accents stored apart from their letters"]
    [(letter-spacing) "Letter-spaced words"]
    [(formula) "Formulas the converter could not read"]
    [(picture-text) "Text found inside pictures"]
    [else (symbol->string k)]))

(define (text-of b) (string-join (map run-text (block-runs b)) " "))
(define (body? b) (and (eq? (block-kind b) 'text) (member (block-label b) '("text" "paragraph"))))
(define (heading? b) (member (block-label b) '("title" "section_header")))

;; A spacing modifier (an accent typed on its own) just before a letter: "Ciˆencias", "Polit´ecnico".
(define accent-rx #px"[ˆ´˜¨˝`](?=\\p{L})")
(define combining
  (for/hash ([pair (in-list '((#x02C6 . #x0302) (#x00B4 . #x0301) (#x02DC . #x0303) (#x00A8 . #x0308) (#x02DD . #x030B) (#x0060 . #x0300)))])
    (values (integer->char (car pair)) (integer->char (cdr pair)))))
;; The text with each such pair made one composed letter.
(define (fix-accents s)
  (regexp-replace* #px"([ˆ´˜¨˝`])(\\p{L})" s
                   (lambda (all acc letter) (string-normalize-nfc (string-append letter (string (hash-ref combining (string-ref acc 0))))))))

;; Four or more single letters with single spaces between: "A R T I C L E".
(define letter-spacing-rx #px"(?<!\\p{L})\\p{L}(?: \\p{L}){3,}(?!\\p{L})")
(define (remove-letter-spacing s)
  (regexp-replace* letter-spacing-rx s (lambda (all) (regexp-replace* #rx" " all ""))))

;; The marks of `blocks` (reading order) in document `d`; only the kinds in `enabled`.
(define (check-blocks blocks d #:enabled [enabled check-kinds])
  (define v (list->vector blocks))
  (define n (vector-length v))
  (define (on? k) (memq k enabled))
  (define (at i) (and (<= 0 i) (< i n) (vector-ref v i)))
  (define marks '())
  (define (mark! i kind note fix) (set! marks (cons (mark i kind note fix) marks)))
  (define has-title? (for/or ([b (in-vector v)]) (equal? (block-label b) "title")))
  (define first-page (for/first ([b (in-vector v)] #:when (block-page b)) (block-page b)))
  (define last-level 1)
  (define seen-pictures (make-hash))
  (for ([b (in-vector v)] [i (in-naturals)])
    (define t (text-of b))
    (when (equal? (block-label b) "section_header") (set! last-level (or (block-level b) 1)))
    ;; a short bold line on its own: a heading read as text
    (when (and (on? 'heading) (body? b) (pair? (block-runs b))
               (andmap (lambda (r) (or (run-bold r) (string=? (string-trim (run-text r)) ""))) (block-runs b))
               (not (string=? (string-trim t) ""))
               (<= (length (string-split t)) 12)
               (not (regexp-match? #px"[.:;]\\s*$" t)))
      (mark! i 'heading (format "This bold line may be a heading (Heading ~a)." last-level) (list 'type "section_header" last-level)))
    ;; a paragraph split at a break: no closing punctuation, the next starts in lower case
    (define nb (at (add1 i)))
    (when (and (on? 'split) nb (body? b) (body? nb)
               (not (regexp-match? #px"[.!?:;\"”)]\\s*$" t))
               (not (string=? (string-trim t) ""))
               (regexp-match? #px"^\\s*\\p{Ll}" (text-of nb)))
      (mark! (add1 i) 'split "This paragraph may continue the one before it (split at a page or column break)." '(join)))
    ;; no title, and a heading at the top of the first page: the title read as a heading
    (when (and (on? 'no-title) (not has-title?) first-page (equal? (block-label b) "section_header")
               (eqv? (block-page b) first-page)
               (not (for/or ([x (in-vector v)] [j (in-range i)]) (equal? (block-label x) "section_header"))))
      (mark! i 'no-title "The document has no title; this heading may be it." '(type "title" #f)))
    ;; "Figure 1: ..." as text next to a picture or table: a caption read as text
    (when (and (on? 'caption) (body? b) (regexp-match? #px"^\\s*(Figure|Fig\\.|Table)\\s+\\d+[.:]" t)
               (for/or ([j (list (sub1 i) (add1 i))]) (let ([x (at j)]) (and x (memq (block-kind x) '(table picture))))))
      (mark! i 'caption "This may be a caption." '(type "caption" #f)))
    (when (and (on? 'accents) (eq? (block-kind b) 'text) (not (equal? (block-label b) "code")) (regexp-match? accent-rx t))
      (mark! i 'accents "Accents here are stored apart from their letters (\"ˆe\" for \"ê\")." '(accents)))
    (when (and (on? 'letter-spacing) (eq? (block-kind b) 'text) (regexp-match? letter-spacing-rx t))
      (mark! i 'letter-spacing "This has letter-spaced words (\"A R T I C L E\")." '(letter-spacing)))
    (when (and (on? 'formula) (equal? (block-label b) "formula") (string=? (string-trim t) ""))
      (define orig (let ([it (docling-item d (block-ref b))]) (and it (jref it "orig" ""))))
      (when (and (string? orig) (not (string=? (string-trim orig) "")))
        (mark! i 'formula "The converter could not read this formula; its original text is kept." '(use-orig))))
    (when (and (on? 'picture-text) (eq? (block-kind b) 'text) (block-ref b) (picture-text? d (block-ref b)))
      (define pic (let loop ([r (block-ref b)] [k 0])
                    (define it (docling-item d r))
                    (define p (and it (jref (jref it "parent" #f) "$ref" #f)))
                    (cond [(or (not p) (> k 64)) #f] [(regexp-match? #rx"^#/pictures/" p) p] [else (loop p (add1 k))])))
      (when (and pic (not (hash-ref seen-pictures pic #f)))
        (hash-set! seen-pictures pic #t)
        (mark! i 'picture-text "This text was found inside the picture above it (a chart's labels)." (list 'delete-picture-text pic)))))
  (sort marks < #:key mark-index))
