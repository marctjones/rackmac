#lang rackmac/part
;; What a change of a .docx document's text becomes before it is made. What is typed looks like what is before it, but for what the change itself says of its
;; letters, a new paragraph is like the one it came from, and what cannot be written back into the file stays as it is: so nobody finds out at Save that something is lost.
;;
;; A paragraph can be changed when its break has 'word-paragraph (rackmac-docx/text.rkt). A break of a table is never taken away, nor
;; one between two paragraphs that are not in the same cell, nor the last, nor the end of a section, which has the settings of its pages. Neither is part of a field: all of it or none. Nothing
;; is typed in a field, or in words that a tracked change has deleted. While changes are tracked, tracked.rkt says what becomes of an edit.
(require racket/list racket/string rackmac/documents rackmac/docx rackmac/text "page-breaks.rkt" "table-changes.rkt" "tracked.rkt")
(provide typed allowed-change paragraph-end changeable? deletable whole-stretches ranges-in dressed)

;; e: as a change-filter gets it -> a change, or #f when nothing of it can be done. What Undo puts back, or a file gives, says itself where pages start.
(define (typed e document)
  (define note (edit-note e))
  (define made (allowed-change (edit-change e) note document))
  (if (and (document-change? made) (not (memq (hash-ref note 'purpose 'edit) '(undo redo))) (not (hash-ref note 'wordprocessor-read #f)))
      (with-page-starts document made)
      made))
;; note: what goes with the change: its author, and what it is for. A command that puts more on top of this asks for it, and commits what comes of that as it is.
(define (allowed-change change note document)
  (define asked (if (document-change? change) (document-change-edits change) '()))
  (cond
    ;; what Undo puts back was there before; a command for formatting puts in no text, and one for tables says itself what its text is
    [(or (null? asked) (hash-ref note 'wordprocessor-structure #f) (memq (hash-ref note 'purpose 'edit) '(undo redo background))) change]
    [(row-by-tab document asked (and (tracking? document) (list (author-of note) (time-stamp)))) => (lambda (row) (and (not (and (tracking? document) (other-format document))) row))]
    [else
     (define each (if (hash-ref note 'each-letter #f) (append-map (lambda (one) (by-look document one)) asked) asked))
     (define in-order (sort each < #:key first))
     (define its-edits (map (lambda (one) (allowed-edits document one)) in-order))
     (define allowed (append* its-edits))
     (define (with-its-letters made) (letters-said made change in-order its-edits))
     (define-values (its-next others) (after-heading document allowed (and (tracking? document) (not (other-format document)) (author-of note))))
     (cond [(null? allowed) #f]
           [(tracking? document)
            (define-values (made sets) (tracked-edits document allowed (author-of note) (time-stamp)))
            (and (or (pair? made) (pair? sets)) (with-its-letters (dressed document made (append its-next sets) others)))]
           [else (with-its-letters (dressed document allowed its-next others))])]))
;; The change that was made of these edits, with what the one that was asked for says of the letters that it puts in (rackmac #1012). allowed: of each edit, those
;; that may be made of it. Its words are one of them, and stay one when they are tracked.
(define (letters-said made asked edits allowed)
  (define (of-letters said) (filter (lambda (s) (memq (third s) (cons 'link letters))) said))
  (define-values (sets removals) (values (of-letters (document-change-sets asked)) (of-letters (document-change-removals asked))))
  (define (puts-in? one) (not (string=? (third one) "")))
  (define made-edits (document-change-edits made))
  ;; where each of these begins, in the text that they give
  (define (starts edits)
    (for/fold ([its '()] [shift 0] #:result (reverse its)) ([e (in-list edits)])
      (values (cons (+ (first e) shift) its) (+ shift (- (string-length (third e)) (- (second e) (first e)))))))
  (cond
    [(and (null? sets) (null? removals)) made]
    [else
     ;; (list where-asked where-made string) of those that are put in
     (define words
       (for/list ([w (in-list (for/list ([one (in-list edits)] [its (in-list allowed)] [at (in-list (starts edits))] #:when (ormap puts-in? its)) (list at (third one))))]
                  [place (in-list (for/list ([e (in-list made-edits)] [at (in-list (starts made-edits))] #:when (puts-in? e)) at))])
         (list (first w) place (second w))))
     (define (moved said)
       (for*/list ([s (in-list said)] [w (in-list words)]
                   [string (in-value (third w))]
                   [a (in-value (max 0 (- (first s) (first w))))] [b (in-value (min (string-length string) (- (second s) (first w))))] #:when (< a b)
                   [run (in-list (regexp-match-positions* #rx"[^\r\n]+" string a b))]
                   ;; without what a file cannot have as a letter
                   [from (in-value (string-length (plain (substring string 0 (car run)))))] [to (in-value (string-length (plain (substring string 0 (cdr run)))))] #:when (< from to))
         (list* (+ (second w) from) (+ (second w) to) (cddr s))))
     (document-change-with made #:set (moved sets) #:remove (moved removals))]))
;; An edit whose letters each take the place of one (rackmac #1012), as edits of letters that look the same, so that each new one has the look of the old.
(define (by-look document one)
  (define-values (from to string) (values (first one) (second one) (third one)))
  (cond
    [(= (string-length string) (- to from))
     (define places
       (remove-duplicates (sort (list* from to (for*/list ([r (in-list (property-set-in (document-properties document) from to))] [place (in-list (list (first r) (second r)))] #:when (< from place to)) place)) <)))
     (for/list ([a (in-list places)] [b (in-list (rest places))]) (list a b (substring string (- a from) (- b from))))]
    [else (list one)]))
(define (author-of note) (hash-ref note 'author "Author"))

;; Enter at the end of a paragraph whose style asks for another one after it, as a heading's does: the new, empty paragraph has that. In the
;; text it is the one that keeps the old break. What to set and to take away there; nothing for any other edit. me: who it is a tracked change of, or #f.
(define (after-heading document edits me)
  (define place (and (pair? edits) (first (first edits))))
  (define end (and place (null? (rest edits)) (equal? (rest (first edits)) (list place "\n")) (paragraph-end document place)))
  (define said (if (and end (= end place)) (said-at document place) (hash)))
  (define next (hash-ref said 'word-next #f))
  (cond
    [(and next (> place (line-start (document-text document) place)))
     (define at (add1 place))
     (define (kept? key) (or (pair? key) (memq key '(word-file word-edges word-other-format word-tracking only-to-read author-restriction)) (memq key of-its-own)))
     (define its (filter (lambda (p) (not (kept? (car p)))) next))
     (define old (hash-ref said 'word-paragraph-was #f))
     (define record
       (and me (not (equal? me (first (hash-ref said 'inserted '(#f)))))
            (next-record old (paragraph-says (lambda (key) (hash-ref said key #f))) (paragraph-says (lambda (key) (let ([p (assoc key its)]) (and p (cdr p)))))
                         paragraph-properties me (time-stamp))))
     (values (append (if record (list (list at (add1 at) 'word-paragraph-was record)) '()) (for/list ([p (in-list its)]) (list at (add1 at) (car p) (cdr p))))
             (for/list ([key (in-hash-keys said)] #:unless (kept? key)) (list at (add1 at) key)))]
    [else (values '() '())]))

;; ---- places -----------------------------------------------------------------------------------------

(define (said-at document place) (property-set-at (document-properties document) place))
(define (size document) (rope-length (document-text document)))
(define (line-start text place) (rope-line->offset text (rope-offset->line text place)))

;; Where the break is that ends the paragraph a place is in, or #f after the last one.
(define (paragraph-end document place)
  (define text (document-text document))
  (define end (rope-line-end text (rope-offset->line text place)))
  (cond [(= end (rope-length text)) #f]
        [(eq? (hash-ref (said-at document end) 'word-break #f) 'line) (paragraph-end document (add1 end))]
        [else end]))
(define (changeable? document end) (and end (hash-ref (said-at document end) 'word-paragraph #f) #t))

;; Whether the paragraph that ends here and the one after it can become one.
(define (joins? document end)
  (define next (and (< (add1 end) (size document)) (paragraph-end document (add1 end))))
  (define (ends place) (hash-ref (said-at document place) 'ends #f))
  (and next (changeable? document end) (changeable? document next) (not (hash-ref (said-at document end) 'word-section #f))
       (if (ends end)
           (and (eq? (ends end) 'cell-paragraph) (memq (ends next) '(cell-paragraph cell)) #t)
           (not (ends next)))))

(define (ranges-in document from to keys) (filter (lambda (p) (memq (third p) keys)) (property-set-in (document-properties document) from to)))
(define (fields-in document from to) (ranges-in document from to '(word-field)))

;; ---- what of an edit can be done ----------------------------------------------------------------------

;; An edit as those that may be made of it, in order. The text goes where the edit began.
(define (allowed-edits document one)
  (define-values (from to) (values (first one) (second one)))
  (define string (plain (third one)))
  (define gone (deletable document from to))
  (define n (size document))
  (define at-end? (and (= from n) (> n 0) (not (paragraph-end document from))))
  (define here (paragraph-end document (if at-end? (sub1 n) from)))
  (define takes-text?
    (and (changeable? document here)
         (for/and ([f (in-list (ranges-in document (max 0 (sub1 from)) (min n (add1 from)) '(word-field deleted)))]) (not (< (first f) from (second f))))))
  (cond
    [(string=? string "") (for/list ([g (in-list gone)]) (list (car g) (cdr g) ""))]
    [(not takes-text?) '()]
    ;; below the last paragraph there is none to type in, so it is a new one
    [at-end? (list (list n n (if (string-suffix? string "\n") string (string-append string "\n"))))]
    [(and (pair? gone) (= (car (first gone)) from))
     (cons (list from (cdr (first gone)) string) (for/list ([g (in-list (rest gone))]) (list (car g) (cdr g) "")))]
    [else (cons (list from from string) (for/list ([g (in-list gone)]) (list (car g) (cdr g) "")))]))

;; Without what a .docx file cannot have in it as a letter: the marks that stand for objects, and control characters.
(define (plain s) (regexp-replace* #px"[\u0000-\u0008\u000b-\u001f\uFFFC\uFFFE\uFFFF]" (regexp-replace* #px"\r\n?" s "\n") ""))

;; The stretches of from..to that can be taken away, as (from . to), none touching the next; and those that something can be said of, with every break.
(define (deletable document from to) (stretches-in document from to (lambda (end) (joins? document end))))
(define (whole-stretches document from to) (stretches-in document from to (lambda (_end) #t)))
(define (stretches-in document from to break-too?)
  (let loop ([at from] [stretches '()])
    (define end (and (< at to) (paragraph-end document at)))
    (cond
      [(>= at to) (reverse stretches)]
      [(not (changeable? document end)) (if end (loop (add1 end) stretches) (reverse stretches))]
      [else
       (define words (without-parts-of-fields document at (min end to)))
       (define break (if (and (< end to) (break-too? end)) (list (cons end (add1 end))) '()))
       (loop (add1 end) (for/fold ([all stretches]) ([s (in-list (append words break))]) (with-stretch all s)))])))
(define (with-stretch stretches s)
  (cond [(= (car s) (cdr s)) stretches]
        [(and (pair? stretches) (= (cdr (first stretches)) (car s))) (cons (cons (car (first stretches)) (cdr s)) (rest stretches))]
        [else (cons s stretches)]))
(define (without-parts-of-fields document from to)
  (define cut (filter (lambda (f) (or (< (first f) from) (> (second f) to))) (fields-in document from to)))
  (for/fold ([left (list (cons from to))]) ([f (in-list cut)])
    (append* (for/list ([s (in-list left)])
               (list (cons (car s) (max (car s) (min (cdr s) (first f)))) (cons (min (cdr s) (max (car s) (second f))) (cdr s)))))))

;; ---- how the new text looks ---------------------------------------------------------------------------

;; more, less: other settings and removals, in the text that the edits give.
(define (dressed document edits [more '()] [less '()])
  (define properties (document-properties document))
  (define n (size document))
  (define-values (sets removals _shift)
    (for/fold ([sets more] [removals less] [shift 0]) ([e (in-list edits)])
      (define-values (from to string) (values (first e) (second e) (third e)))
      (define-values (added taken) (if (string=? string "") (values '() '()) (look-of document properties n from to string (+ from shift))))
      (values (append added sets) (append taken removals) (+ shift (- (string-length string) (- to from))))))
  (text-change document edits #:set sets #:remove removals))

;; The settings and removals for a string that goes in at `at` of the new text. A property is the string's by itself only where a range
;; goes on at both sides of it.
(define (look-of document properties n from to string at)
  (define end (or (paragraph-end document (min from (sub1 n))) (sub1 n)))
  (define its-break (or (paragraph-end document (min to (sub1 n))) end))      ; the one that is left when two are joined
  (define of-paragraph (property-set-at properties its-break))
  ;; the mark of a note does not say how the words beside it look
  (define (mark? i) (let ([o (hash-ref (property-set-at properties i) 'word-object #f)]) (and o (memq (first o) '(footnote endnote note-mark)) #t)))
  (define (letter-after i) (if (and (< i its-break) (mark? i)) (letter-after (add1 i)) (min i its-break)))
  (define (letter-before i) (and (> i (line-start (document-text document) from)) (if (mark? (sub1 i)) (letter-before (sub1 i)) (sub1 i))))
  (define beside
    (property-set-at properties
                     (cond [(and (< from to) (< from end)) (letter-after from)]       ; what takes the place of words looks like the first of them
                           [(and (< from n) (letter-before from))]
                           [else (letter-after to)])))
  (define around
    (for/fold ([h (hash)]) ([p (in-list (property-set-in properties (max 0 (sub1 from)) (min n (add1 to))))] #:when (and (< (first p) from) (> (second p) to)))
      (hash-set h (third p) (fourth p))))
  (define level (hash-ref of-paragraph 'word-outline #f))
  (define of-letters
    (let ([h (for/hash ([k (in-list (cons 'word-language letters))] #:when (hash-ref beside k #f)) (values k (hash-ref beside k)))]) (if level (hash-set h 'heading level) h)))
  ;; one that is a single piece in its file, as a caption is in a Docling document, gets another line and not a paragraph after it
  (define of-break
    (let ([said (for/hash ([(k v) (in-hash of-paragraph)] #:unless (or (memq k of-its-own) (pair? k))) (values k v))])
      (if (hash-ref of-paragraph 'word-one-piece #f) (hash-set said 'word-break 'line) (hash-set said 'word-paragraph 'new))))
  (define of-this-break
    (if (memq (hash-ref of-paragraph 'ends #f) '(cell cell-paragraph)) (hash-set of-break 'ends 'cell-paragraph) of-break))
  ;; Of letters only a link, the file and the tracking go on by themselves: what is said of the breaks at both sides is not the letters'.
  (define (differences a b wanted break?)
    (values (for/list ([(k v) (in-hash wanted)] #:unless (equal? (hash-ref around k #f) v)) (list a b k v))
            (for/list ([k (in-hash-keys around)]
                       #:unless (hash-has-key? wanted k)
                       #:unless (or (pair? k) (and (not break?) (memq k '(link word-file word-edges word-other-format word-tracking only-to-read author-restriction)))))
              (list a b k))))
  (let loop ([lines (regexp-split #rx"\n" string)] [at at] [sets '()] [removals '()])
    (define after (+ at (string-length (first lines))))
    (define-values (s1 r1) (if (= at after) (values '() '()) (differences at after of-letters #f)))
    (cond
      [(null? (rest lines)) (values (append s1 sets) (append r1 removals))]
      [else
       (define-values (s2 r2) (differences after (add1 after) of-this-break #t))
       (loop (rest lines) (add1 after) (append s2 s1 sets) (append r2 r1 removals))])))
