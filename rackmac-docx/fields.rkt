#lang racket/base
;; Fields (docs/RICH-DOCUMENTS-DESIGN.md §3.1): every field with the result Word last stored, a
;; check of whether that result is still right, and an update for the cases that cannot be wrong.
;;
;; Status of each field:
;;   'current          the stored result is what the field would show now
;;   'stale            it is not: a cross-reference to a paragraph that was renumbered, or to
;;                     bookmarked text that changed, or a SEQ number out of order
;;   'page-dependent   PAGE, NUMPAGES, PAGEREF...: depend on pagination, which Rackmac does not do;
;;                     Word updates them when it prints or saves as PDF
;;   'word-updates     TOC, TOA, INDEX...: Word rebuilds them
;;   'missing-target   a REF or PAGEREF whose bookmark is gone (Word would show an error)
;;   'not-checked      anything else, including REF switches whose result Rackmac cannot predict
;; Rackmac never guesses (the numbering engine's rule): a numbered cross-reference counts as stale
;; only when its stored text is recognisably a label of the target's numbering level -- the level's
;; whole label ("Section 1.01"), that without its last full stop, as Word writes it, or its number alone ("1.01") -- but not the current one; and
;; `update-fields` changes only those, a REF to bookmarked text, and a plain SEQ, each into the same
;; form it had. It updates only fields whose begin, separator and end sit in runs of their own at
;; the top level of one paragraph with no tracked change in the result; others are listed.
(require racket/list racket/promise racket/string "package.rkt" "xml.rkt" "model.rkt" "numbering.rkt" "revisions.rkt")
(provide (struct-out field) docx-fields update-fields paragraph-references)

;; kind: 'complex or 'simple; switches: list of strings ("r" "h" ...); target: bookmark name or #f;
;; expected: what it should read, when known; updatable?: whether update-fields may change it.
;; ordinal: its place among the fields that end in that paragraph. within: which of the paragraph's kids are its result, (from . to), or #f where it has none in one paragraph.
(struct field (para-id ordinal kind type instr switches target result status expected updatable? within) #:transparent)

(define (normalize s) (string-normalize-spaces (or s "")))

(define (parse-instr s)
  (define toks (map (lambda (t) (string-trim t "\"")) (regexp-match* #px"\"[^\"]*\"|\\S+" (string-trim s))))
  (define type (if (pair? toks) (string-upcase (car toks)) ""))
  (define rest (if (pair? toks) (cdr toks) '()))
  (define target (and (pair? rest) (not (string-prefix? (car rest) "\\")) (car rest)))
  (define switches (for/list ([t (in-list rest)] #:when (string-prefix? t "\\")) (string-downcase (substring t 1))))
  (define looks (for/list ([t (in-list rest)] [next (in-list (if (pair? rest) (cdr rest) '()))] #:when (equal? t "\\*")) (string-downcase next)))
  (values type target switches looks))
;; Words as a field shows them that asks for a look, such as \\* Upper.
(define (looking s looks)
  (for/fold ([s s]) ([l (in-list looks)])
    (case l
      [("upper") (string-upcase s)]
      [("lower") (string-downcase s)]
      [("firstcap") (regexp-replace #px"^\\p{Ll}" s string-upcase)]
      [("caps") (regexp-replace* #px"(?<!\\S)\\p{Ll}" s string-upcase)]
      [else s])))

;; ---- bookmarks -----------------------------------------------------------------------------

;; name -> (cons paragraph-id text), text in the accepted view. A bookmark that starts at body
;; level (around whole paragraphs) belongs to the paragraph after it.
(define (bookmarks blocks)
  (define names (make-hash))   ; w:id -> name
  (define open (make-hash))    ; w:id -> output port
  (define out (make-hash))
  (define pending '())         ; body-level starts waiting for their paragraph
  (define (add! s) (for ([o (in-hash-values open)]) (write-string s o)))
  (define (start! e pid)
    (define id (x-attr e 'w:id))
    (hash-set! names id (x-attr e 'w:name))
    (hash-set! open id (open-output-string))
    (hash-set! out (x-attr e 'w:name) (cons pid #f)))
  (define (end! e)
    (define id (x-attr e 'w:id))
    (define o (hash-ref open id #f))
    (when o
      (define name (hash-ref names id))
      (hash-set! out name (cons (car (hash-ref out name)) (get-output-string o)))
      (hash-remove! open id)))
  (let walk-blocks ([bs blocks])
    (for ([b (in-list bs)])
      (cond
        [(para? b)
         (for ([e (in-list (reverse pending))]) (start! e (para-id b)))
         (set! pending '())
         (let walk ([kids (para-kids b)])
           (for ([i (in-list kids)])
             (cond
               [(run? i) (add! (run-text i))]
               [(rev? i) (unless (memq (rev-kind i) '(del moveFrom)) (walk (rev-kids i)))]
               [(wrap? i) (walk (wrap-kids i))]
               [(and (x? i) (eq? (x-name i) 'w:bookmarkStart)) (start! i (para-id b))]
               [(and (x? i) (eq? (x-name i) 'w:bookmarkEnd)) (end! i)])))
         (add! " ")]
        [(tbl? b) (for* ([r (in-list (tbl-kids b))] #:when (row? r) [c (in-list (row-kids r))] #:when (cell? c)) (walk-blocks (cell-kids c)))]
        [(and (x? b) (eq? (x-name b) 'w:bookmarkStart)) (set! pending (cons b pending))]
        [(and (x? b) (eq? (x-name b) 'w:bookmarkEnd)) (end! b)])))
  (for ([(name v) (in-hash out)]) (hash-set! out name (cons (car v) (string-trim (or (cdr v) "")))))
  out)

;; ---- finding fields --------------------------------------------------------------------------

(define (fld-type it) (and (x? it) (eq? (x-name it) 'w:fldChar) (x-attr it 'w:fldCharType)))
(define (run-only-fldchar r)              ; the fldChar type when the run holds nothing else
  (define items (filter x? (run-items r)))
  (and (= (length items) 1) (fld-type (car items))))

;; A complex field at the top level of a paragraph: indices of its begin, separate and end runs.
(struct span* (begin sep end clean?) #:transparent)

;; -> list of (list kind para instr result-kids span) for each outermost field in the paragraph;
;; spans across paragraphs come back with result #f.
(define (paragraph-fields p state)
  (define kids (list->vector (para-kids p)))
  (define found '())
  (define (text-of ks) (para-text (para #f '() #f ks)))
  (for ([i (in-range (vector-length kids))])
    (define k (vector-ref kids i))
    (cond
      [(and (wrap? k) (eq? (wrap-name k) 'w:fldSimple) (= (hash-ref state 'depth 0) 0))
       (set! found (cons (list 'simple p (or (cdr (or (assq 'w:instr (wrap-attrs k)) '(#f . ""))) "") (wrap-kids k) i) found))]
      [(run? k)
       (for ([it (in-list (run-items k))] #:when (x? it))
         (define t (fld-type it))
         (define depth (hash-ref state 'depth 0))
         (cond
           [(equal? t "begin")
            (when (= depth 0)
              (hash-set! state 'start (list p i))
              (hash-set! state 'instr (open-output-string))
              (hash-set! state 'sep #f)
              (hash-set! state 'clean (and (run-only-fldchar k) #t)))
            (hash-set! state 'depth (add1 depth))]
           [(and (equal? t "separate") (= depth 1))
            (hash-set! state 'sep (list p i))
            (unless (run-only-fldchar k) (hash-set! state 'clean #f))]
           [(equal? t "end")
            (hash-set! state 'depth (max 0 (sub1 depth)))
            (when (= depth 1)
              (define start (hash-ref state 'start))
              (define sep (hash-ref state 'sep))
              (define same? (and (eq? (car start) p) (or (not sep) (eq? (car sep) p))))
              (define result (and same? sep (for/list ([j (in-range (add1 (cadr sep)) i)]) (vector-ref kids j))))
              (define clean? (and same? sep (hash-ref state 'clean) (run-only-fldchar k)
                                  (andmap run? (or result '()))
                                  (for/and ([j (in-range (add1 (cadr start)) (cadr sep))]) (run? (vector-ref kids j)))))
              (set! found (cons (list 'complex (car start) (get-output-string (hash-ref state 'instr)) result
                                      (span* (cadr start) (and sep (cadr sep)) i clean?))
                                found)))]
           [(and (memq (x-name it) '(w:instrText w:delInstrText)) (= depth 1) (not (hash-ref state 'sep #f)))
            (write-string (x-text it) (hash-ref state 'instr))]
           [(and (> depth 0) (eq? (x-name it) 'w:instrText) (> depth 1)) (void)]))]
      [(and (rev? k) (> (hash-ref state 'depth 0) 0)) (hash-set! state 'clean #f)]
      [else (void)]))
  (reverse found))

;; ---- checking --------------------------------------------------------------------------------

(define page-types '("PAGE" "NUMPAGES" "SECTIONPAGES" "SECTION" "PAGEREF"))
(define word-types '("TOC" "TOA" "INDEX" "TA" "TC" "XE" "RD"))

;; What a reference to a numbered paragraph can say, and a regexp for any label of the same shape: with numbers or letters where the template has its numbers.
(struct form (text shape))
(define (matches? f s) (regexp-match? (pregexp (string-append "^" (form-shape f) "$")) s))
(define (form-of text template) (form text (string-join (map regexp-quote (regexp-split #rx"%[1-9]" template)) "(?:[0-9]+|[A-Za-z]{1,2}|[ivxlcdmIVXLCDM]+)")))
(define (without-stop f) (form (regexp-replace #rx"[.]$" (form-text f) "") (regexp-replace #rx"[\\][.]$" (form-shape f) "")))
(define (known? l) (and l (not (label-unsupported? l)) (label-template l) #t))
(define (forms-of l)
  (define whole (form-of (label-text l) (label-template l)))
  (define number (regexp-match #rx"%[1-9](?:.*%[1-9])?" (label-template l)))
  (append (list whole (without-stop whole)) (if (and number (label-number l)) (list (form-of (label-number l) (car number))) '())))

;; For each numbered paragraph, by its id, what \w gives: its number after those of the levels above it that it does not say itself, such as 1(a) for the (a) below
;; 1. A full stop goes at the end and before a bracket. Not compared with Word yet; Word writes its own when it updates its fields.
(define (full-forms d labels)
  (define above (make-hash))          ; list -> the latest paragraph of each level, (list level form) each, the deepest first
  (for*/hash ([p (in-list (all-paragraphs (accept-all (docx-body d))))]
              [l (in-value (hash-ref labels (para-id p) #f))]
              #:when (known? l))
    (define level (label-level l))
    (define own (form-of (label-text l) (label-template l)))
    (define over (filter (lambda (a) (< (first a) level)) (hash-ref above (label-num-id l) '())))
    (define says-higher? (for/or ([k (in-list (regexp-match* #rx"%([1-9])" (label-template l) #:match-select cadr))]) (<= (string->number k) level)))
    (define full (if (or says-higher? (null? over)) own (joined (second (first over)) own)))
    (hash-set! above (label-num-id l) (cons (list level full) over))
    (values (para-id p) (without-stop full))))
(define (joined a b)
  (define first-part (if (regexp-match? #px"^[[:alnum:]]" (form-text b)) a (without-stop a)))
  (form (string-append (form-text first-part) (form-text b)) (string-append (form-shape first-part) (form-shape b))))
(define (paragraph-references d) (for/hash ([(id f) (in-hash (full-forms d (docx-numbering-labels d)))]) (values id (form-text f))))

(define (docx-fields d)
  (define body (docx-body d))
  (define accepted (accept-all body))
  (define marks (for/hash ([(name its) (in-hash (bookmarks accepted))]) (values (string-foldcase name) its)))      ; Word takes A and a for the same
  (define (marked target) (and target (hash-ref marks (string-foldcase target) #f)))
  ;; Whether something has this name where `bookmarks` does not look: in a content control, a note or a header, or given by a SET or ASK field.
  (define elsewhere (delay (names-elsewhere d accepted)))
  (define (gone-or-elsewhere target) (if (and target (hash-has-key? (force elsewhere) (string-foldcase target))) 'not-checked 'missing-target))
  (define labels (docx-numbering-labels d))
  (define full (full-forms d labels))
  (define state (make-hasheq))
  (define seq (make-hash))
  (append*
   (for/list ([p (in-list (all-paragraphs body))])
     (for/list ([f (in-list (paragraph-fields p state))] [ordinal (in-naturals)])
       (define-values (type target switches looks) (parse-instr (caddr f)))
       (define result-kids (cadddr f))
       (define result (and result-kids (para-text (para #f '() #f result-kids))))
       (define numeric? (ormap (lambda (s) (member s '("r" "n" "w"))) switches))
       (define cleanish? (or (eq? (car f) 'simple) (span*-clean? (list-ref f 4))))
       (define-values (status expected)
         (cond
           [(not result) (values (if (member type word-types) 'word-updates 'not-checked) #f)]
           [(member type page-types)
            (if (and (equal? type "PAGEREF") target (not (marked target)))
                (values (gone-or-elsewhere target) #f)
                (values 'page-dependent #f))]
           [(member type word-types) (values 'word-updates #f)]
           [(equal? type "REF")
            (define bm (marked target))
            (cond
              [(not bm) (values (gone-or-elsewhere target) #f)]
              ;; what a bookmark of Word's own was round is deleted: it stands in another paragraph now, which is not what was meant
              [(and (string=? (cdr bm) "") (regexp-match? #rx"^(?i:_ref)" target)) (values 'missing-target #f)]
              [(ormap (lambda (s) (member s '("p" "f" "d"))) switches) (values 'not-checked #f)]
              [(not numeric?)
               (define want (looking (normalize (cdr bm)) looks))
               (cond [(equal? (normalize result) want) (values 'current want)]
                     [(string=? want "") (values 'not-checked #f)]      ; it is round no words, such as round a picture
                     [else (values 'stale want)])]
              [else
               (define l (hash-ref labels (car bm) #f))
               (define r (normalize result))
               (define whole (hash-ref full (car bm) #f))
               (cond
                 [(not (known? l)) (values 'not-checked #f)]
                 [(and (member "w" switches) (equal? r (form-text whole))) (values 'current r)]
                 ;; the paragraph may be on another level now
                 [(and (member "w" switches) (for/or ([f (in-hash-values full)]) (matches? f r))) (values 'stale (form-text whole))]
                 [else
                  (define forms (forms-of l))
                  (define its (findf (lambda (f) (matches? f r)) forms))
                  (cond
                    [(member r (map form-text forms)) (values 'current r)]
                    [its (values 'stale (form-text its))]
                    [else (values 'not-checked #f)])])])]
           [(equal? type "SEQ")
            (cond
              [(or (not target) (eq? (hash-ref seq target 0) 'unknown)) (values 'not-checked #f)]
              [(ormap (lambda (s) (member s '("r" "c" "h" "s"))) switches)
               (hash-set! seq target 'unknown)       ; a reset or repeat: later numbers are not predictable
               (values 'not-checked #f)]
              [else
               (define n (add1 (hash-ref seq target 0)))
               (hash-set! seq target n)
               (define want (number->string n))
               (values (if (equal? (normalize result) want) 'current 'stale) want)])]
           [else (values 'not-checked #f)]))
       (field (para-id p) ordinal (car f) type (string-trim (caddr f)) switches target result status expected
              (and (eq? status 'stale) expected cleanish? #t)
              (let ([at (list-ref f 4)])
                (cond [(not result-kids) #f]
                      [(span*? at) (cons (add1 (span*-sep at)) (span*-end at))]
                      [else (cons at (add1 at))])))))))

;; The names of all bookmarks and SET and ASK fields, whatever they are in, as the keys of a hash.
(define (names-elsewhere d accepted)
  (define names (make-hash))
  (define (name! s) (hash-set! names (string-foldcase s) #t))
  (define (look! e)
    (when (x? e)
      (case (x-name e)
        [(w:bookmarkStart) (name! (x-attr e 'w:name ""))]
        [(w:instrText) (code! (x-text e))]
        [(w:fldSimple) (code! (x-attr e 'w:instr ""))])
      (for-each look! (x-kids e))))
  (define (code! s) (let ([m (regexp-match #px"^\\s*(?i:SET|ASK)\\s+\"?([^\\s\"]+)" s)]) (when m (name! (second m)))))
  ;; what a paragraph has at its own level `bookmarks` has seen, so what is new here is in something else
  (for ([b (in-list accepted)]) (look! (block->x b)))
  (for ([name (in-list (package-names (docx-pkg d)))] #:when (regexp-match? #rx"^word/(footnotes|endnotes|header[0-9]*|footer[0-9]*|comments)[.]xml$" name))
    (look! (xdoc-root (package-xdoc (docx-pkg d) name))))
  names)

;; ---- updating --------------------------------------------------------------------------------

(define (to-deleted e)
  (cond [(x? e) (x (case (x-name e) [(w:t) 'w:delText] [(w:instrText) 'w:delInstrText] [else (x-name e)]) (x-attrs e) (map to-deleted (x-kids e)))]
        [else e]))

;; -> (values docx updated-fields not-updated-stale-fields). With #:track (cons author date), the
;; old result becomes a tracked deletion and the new one a tracked insertion.
(define (update-fields d #:track [track #f])
  (define fs (docx-fields d))
  (define todo (for/hash ([f (in-list fs)] #:when (field-updatable? f)) (values (cons (field-para-id f) (field-ordinal f)) f)))
  (define (new-result old-kids text)
    (define rpr (for/or ([k (in-list old-kids)]) (and (run? k) (run-rpr k))))
    (define new-run (run '() rpr (list (x 'w:t '((xml:space . "preserve")) (list text)))))
    (if track
        (let ([attrs `((w:id . "0") (w:author . ,(car track)) (w:date . ,(cdr track)))])
          (list (rev 'del attrs (for/list ([k (in-list old-kids)]) (if (run? k) (struct-copy run k [items (map to-deleted (run-items k))]) k)))
                (rev 'ins attrs (list new-run))))
        (list new-run)))
  (define state (make-hasheq))
  (define updated '())
  (define body
    (map-paragraphs
     (lambda (p)
       (define fields (paragraph-fields p state))
       (define kids (list->vector (para-kids p)))
       ;; Replacements by index range, applied from the right so earlier indices stay valid.
       (define edits
         (sort
          (filter values
                  (for/list ([f (in-list fields)] [ordinal (in-naturals)])
                    (define key (cons (para-id p) ordinal))
                    (define fl (hash-ref todo key #f))
                    (cond
                      [(not fl) #f]
                      [(eq? (car f) 'simple)
                       (set! updated (cons fl updated))
                       (define i (list-ref f 4))
                       (define w (vector-ref kids i))
                       (list i (add1 i) (list (struct-copy wrap w [kids (new-result (wrap-kids w) (field-expected fl))])))]
                      [else
                       (define sp (list-ref f 4))
                       (set! updated (cons fl updated))
                       (list (add1 (span*-sep sp)) (span*-end sp) (new-result (cadddr f) (field-expected fl)))])))
          > #:key car))
       (define new-kids
         (for/fold ([ks (vector->list kids)]) ([e (in-list edits)])
           (append (take ks (car e)) (caddr e) (drop ks (cadr e)))))
       (list (struct-copy para p [kids new-kids])))
     (docx-body d)))
  (values (docx-with-body d body)
          (reverse updated)
          (filter (lambda (f) (and (eq? (field-status f) 'stale) (not (field-updatable? f)))) fs)))
