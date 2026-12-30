#lang racket/base
;; A changed text back into the document it was read from (docs/WORD-PROCESSOR.md, step 4). The text does not say all that is in the
;; file, so nothing is written from the text alone. It is compared with what the document gives when it is read, and what differs
;; is done to the document's own paragraphs, with the pieces that ops.rkt is made of. A paragraph that is the same stays the very one it was, and in a changed one all that was not
;; touched stays: pictures, notes, fields, bookmarks and what this program knows nothing of.
;;
;; In this order, each on the document that the one before gave:
;;   tables               their rows and columns, and new ones (tables.rkt)
;;   the words            paragraphs are told apart by 'word-paragraph, and words within them by a shortest edit script
;;   links                put on words and taken off
;;   answers              tracked changes of formatting that the text has no longer: gone, or with what was there before (revision-changes.rkt)
;;   paragraphs           their style, number, alignment and the space round them, and what these were where that is tracked
;;   characters           what their formatting was where that is tracked, and then their formatting and their language
;;   changes              which of them are tracked as inserted or deleted, and whether further ones are to be (revision-changes.rkt)
;;   comments             new ones, answers, changed ones and those that are gone (comment-changes.rkt)
;; Last, what the document no longer uses goes from its file (leftovers.rkt).
;; After each the document is read again. Its words must be exactly those that are wanted, or it is refused: a mistake here must not
;; reach a file.
;;
;; Only what differs from what the styles already say is written.
(require racket/contract/base racket/list racket/string
         "comment-changes.rkt" "diff.rkt" (only-in "format.rkt" with-link-rel) "leftovers.rkt" "looks.rkt" "model.rkt" "ops.rkt" (only-in "protection.rkt" with-track-revisions) "revision-changes.rkt" "styles.rkt" "tables.rkt" "text.rkt" "xml.rkt" (submod "ops.rkt" internals))
(provide (contract-out
          ;; An exn:fail:user says why it cannot be written.
          ;; part: the one that the body is from, as docx->text has it. Then what the text says of the document as a whole counts for nothing, and all that is in the file stays there.
          [docx-with-text (->* (docx? word-text?) (#:part (or/c #f string?)) docx?)]))

(define (cannot-write why)
  (raise-user-error (string-append "This change cannot be saved in the .docx file: " why ".")))

(define (docx-with-text given all-wanted #:part [part #f])
  (define (links d now want) (with-links d now want (or part (docx-main d))))
  (define of-words (list with-words links with-answers with-paragraphs with-old-letters with-characters with-revisions with-cells))
  (define d0 (with-a-paragraph given))
  (with-handlers ([exn:fail:docx-op? (lambda (e) (cannot-write (regexp-replace #rx"^Rackmac cannot do that edit: " (exn-message e) "")))])
    (call-with-id-source d0
      (lambda ()
        (define-values (d wanted) (with-tables d0 all-wanted))
        (define want (read-in wanted))
        (define first-read (as-read d part))
        (unless (or (eq? d d0) (equal? (cells-in first-read) (cells-in want)))
          (cannot-write "the cells of a table would not come out as they are here"))
        (for/fold ([d d] [now first-read] #:result (let ([changed (with-comment-changes d first-read now want)]) (if (or part (eq? changed given)) changed (without-leftovers changed)))) ([step (in-list (if part of-words (append of-words (list with-tracking))))])
          (define next (step d now want))
          (cond [(eq? next d) (check-words now want step) (values d now)]
                [else (define its (read-in (docx->text next #:part part)))
                      (check-words its want step)
                      (values next its)]))))))
;; What a document says before anything is changed in it, for as long as somebody has the document: the copies of unsaved work are all written from the same one.
(define read-before (make-ephemeron-hasheq))
(define (as-read d part)
  (define (read) (read-in (docx->text d #:part part)))
  (if part (read) (or (hash-ref read-before d #f) (let ([made (read)]) (hash-set! read-before d made) made))))
(define (check-words now want step)
  (unless (string=? (content-string now) (content-string want))
    (log-warning "rackmac-docx: the words after ~a are not those that are wanted" (object-name step))
    (cannot-write "the words would not come out as they are here")))

;; What the breaks of tables end, and which cells are merged, in order.
(define (cells-in c)
  (define-values (across down) (values (places (content-by-key c) 'column-span) (places (content-by-key c) 'row-span)))
  (for*/list ([r (in-list (hash-ref (content-by-key c) 'ends '()))] #:unless (eq? (third r) 'cell-paragraph) [i (in-range (first r) (second r))])
    (list (third r) (hash-ref across i 1) (hash-ref down i 1))))

;; ---- a text, ready to be compared ---------------------------------------------------------------------

;; string: with a #\vtab for each break inside a paragraph. by-key: key -> (listof (list from to value)), in order.
;; marks: for each character what there is beside its letter that makes it another one, such as the field it is in, or #f.
(struct content (string by-key marks lines))
;; at: where its break is. id: 'word-paragraph, or #f.
(struct line (from at id))

(define (read-in t)
  (define by-key (for/hash ([same (in-list (group-by third (word-text-settings t)))])
                   (values (third (first same)) (for/list ([s (in-list (sort same < #:key first))]) (list (first s) (second s) (fourth s))))))
  (define s (string-copy (word-text-string t)))
  (for* ([r (in-list (hash-ref by-key 'word-break '()))] #:when (eq? (third r) 'line) [i (in-range (first r) (second r))]) (string-set! s i #\vtab))
  (content s by-key (marks-of by-key (string-length s)) (lines-of s (places by-key 'word-paragraph))))

;; place -> value, for a key that is on single characters.
(define (places by-key key)
  (for*/hasheqv ([r (in-list (hash-ref by-key key '()))] [i (in-range (first r) (second r))]) (values i (third r))))

(define (marks-of by-key length)
  (define marks (make-vector length #f))
  (for* ([key (in-list '(word-field word-object))] [r (in-list (hash-ref by-key key '()))])
    (define said (cons key (if (eq? key 'word-object) (object-name-of (third r)) (third r))))
    (for ([i (in-range (first r) (second r))]) (vector-set! marks i (cons said (or (vector-ref marks i) '())))))
  marks)
;; Which picture or note it is, without the bytes and words of it.
(define (object-name-of value) (list (first value) (let ([detail (third value)]) (if (pair? detail) (first detail) detail))))

(define (lines-of s ids)
  (define length (string-length s))
  (let loop ([i 0] [from 0] [lines '()])
    (cond [(= i length) (reverse (if (< from length) (cons (line from length 'new) lines) lines))]
          [(char=? (string-ref s i) #\newline) (loop (add1 i) (add1 i) (cons (line from i (hash-ref ids i #f)) lines))]
          [else (loop (add1 i) from lines)])))

(define (same-stretch? a from to b b-from b-to)
  (and (= (- to from) (- b-to b-from))
       (for/and ([i (in-range from to)] [j (in-naturals b-from)])
         (and (char=? (string-ref (content-string a) i) (string-ref (content-string b) j))
              (equal? (vector-ref (content-marks a) i) (vector-ref (content-marks b) j))))))

;; ---- tracked changes ---------------------------------------------------------------------------------

(define (with-revisions d now want)
  (define changed (for*/hasheqv ([key (in-list '(inserted deleted))] [r (in-list (differences now want key))] [i (in-range (first r) (second r))]) (values i #t)))
  (cond
    [(hash-empty? changed) d]
    [else
     (define-values (inserted deleted) (values (places (content-by-key want) 'inserted) (places (content-by-key want) 'deleted)))
     (define (state-at i) (list (hash-ref inserted i #f) (hash-ref deleted i #f)))
     (define rows (places (content-by-key now) 'word-row))
     (define-values (in-paragraphs in-rows)
       (for/fold ([in-paragraphs (hash)] [in-rows '()]) ([l (in-list (content-lines now))])
         (define stretches (stretches-of changed state-at (line-from l) (line-at l)))
         (define break? (hash-ref changed (line-at l) #f))
         (cond
           [(and (null? stretches) (not break?)) (values in-paragraphs in-rows)]
           [(line-id l)
            (values (hash-set in-paragraphs (line-id l)
                              (lambda (p)
                                (define with-letters
                                  (for/fold ([kids (para-kids p)]) ([s (in-list stretches)])
                                    (with-state kids (- (first s) (line-from l)) (- (second s) (line-from l)) (first (third s)) (second (third s)))))
                                (define p1 (struct-copy para p [kids with-letters]))
                                (if break? (apply with-break-state p1 (state-at (line-at l))) p1)))
                    in-rows)]
           [(and (null? stretches) (hash-ref rows (line-at l) #f))
            (values in-paragraphs (cons (append (hash-ref rows (line-at l)) (state-at (line-at l))) in-rows))]
           [else (cannot-write "a tracked change was made in a part that is only shown")])))
     (without-idle-moves
      (for/fold ([d (with-each d in-paragraphs)]) ([r (in-list in-rows)]) (apply with-row-state d r)))]))
;; Cells that are inserted or deleted as a tracked change.
(define (with-cells d now want)
  (define changed (remove-duplicates (for*/list ([key (in-list '(cell-inserted cell-deleted))] [r (in-list (differences now want key))] [i (in-range (first r) (second r))]) i)))
  (cond
    [(null? changed) d]
    [else
     (define-values (inserted deleted) (values (places (content-by-key want) 'cell-inserted) (places (content-by-key want) 'cell-deleted)))
     (define ids (for/hasheqv ([l (in-list (content-lines now))]) (values (line-at l) (line-id l))))
     (with-cell-states d
       (for/hash ([i (in-list changed)])
         (values (or (hash-ref ids i #f) (cannot-write "a tracked change was made in a part that is only shown")) (list (hash-ref inserted i #f) (hash-ref deleted i #f)))))]))
;; (list from to state) for each stretch of from..to that is changed and is to have one state.
(define (stretches-of changed state-at from to)
  (for/fold ([found '()] #:result (reverse found)) ([i (in-range from to)] #:when (hash-ref changed i #f))
    (define state (state-at i))
    (if (and (pair? found) (= (second (first found)) i) (equal? (third (first found)) state))
        (cons (list (first (first found)) (add1 i) state) (rest found))
        (cons (list i (add1 i) state) found))))

;; ---- tracked changes of formatting ------------------------------------------------------------------------

;; Two are one change when the same person made them at the same time: what the file says was there before then stays as it is.
(define (same-change? a b) (if (and a b) (equal? (take a 2) (take b 2)) (not (or a b))))
;; Where one of the two has a change of this key that the other has not: place -> (cons its value in now, its value in want), #f for none.
(define (changes-apart now want key)
  (define-values (a b) (values (hash-ref (content-by-key now) key '()) (hash-ref (content-by-key want) key '())))
  (if (and (null? a) (null? b))
      (hasheqv)
      (let ([was (places (content-by-key now) key)] [is (places (content-by-key want) key)])
        (for*/fold ([h (hasheqv)]) ([rs (in-list (list a b))] [r (in-list rs)] [i (in-range (first r) (second r))])
          (define-values (x y) (values (hash-ref was i #f) (hash-ref is i #f)))
          (if (same-change? x y) h (hash-set h i (cons x y)))))))

(define (with-answers d now want)
  (define (gone key restored)
    (define back (places (content-by-key want) restored))
    (for/hasheqv ([(i v) (in-hash (changes-apart now want key))] #:when (car v)) (values i (if (hash-ref back i #f) 'back 'final))))
  (define-values (letters paragraphs) (values (gone 'word-was 'word-restored) (gone 'word-paragraph-was 'word-paragraph-restored)))
  ;; what gets back what the file says was there gets the language of that too, unless the text says another one than the file did
  (define language (if (hash-empty? letters) (hasheqv) (for*/hasheqv ([r (in-list (languages-apart now want))] [i (in-range (first r) (second r))]) (values i (third r)))))
  (define f (docx-formatting d))
  (define in-table (places (content-by-key now) 'ends))
  (if (and (hash-empty? letters) (hash-empty? paragraphs))
      d
      (with-each d
        (for*/hash ([l (in-list (content-lines now))]
                    [stretches (in-value (stretches-of letters (lambda (i) (cons (hash-ref letters i) (hash-ref language i #f))) (line-from l) (line-at l)))]
                    [mark (in-value (hash-ref letters (line-at l) #f))]
                    [paragraph (in-value (hash-ref paragraphs (line-at l) #f))]
                    #:when (or (pair? stretches) mark paragraph))
          (unless (line-id l) (cannot-write "a tracked change was made in a part that is only shown"))
          (values (line-id l)
                  (lambda (p)
                    (define with-letters
                      (for/fold ([kids (para-kids p)]) ([s (in-list stretches)])
                        (map-runs-in-kids kids '() (- (first s) (line-from l)) (- (second s) (line-from l))
                                          (lambda (r)
                                            (define back? (eq? (car (third s)) 'back))
                                            (define answered (struct-copy run r [rpr (answered-rpr (run-rpr r) back?)]))
                                            (if (and back? (cdr (third s)))
                                                (struct-copy run answered [rpr (formatted f p answered 'word-language (cdr (third s)) (hash-has-key? in-table (line-at l)))])
                                                answered)))))
                    (define p1 (struct-copy para p [kids with-letters]))
                    (define p2 (if mark (answered-mark p1 (eq? mark 'back)) p1))
                    (if paragraph (answered-paragraph p2 (eq? paragraph 'back)) p2)))))))

;; Where the text has a change of letters that the document has not yet. Their formatting is still what it was when the file was read. What it was before
;; the change is that with all that was done to it untracked since: the wanted one, but for what the change says.
(define (with-old-letters d now want)
  (define new (for/hasheqv ([(i v) (in-hash (changes-apart now want 'word-was))] #:when (cdr v)) (values i (cdr v))))
  (cond
    [(hash-empty? new) d]
    [else
     (define f (docx-formatting d))
     (define in-table (places (content-by-key now) 'ends))
     (define (here c) (for/list ([key (in-list letter-keys)])
                        (for*/hasheqv ([r (in-list (hash-ref (content-by-key c) key '()))] [i (in-range (first r) (second r))] #:when (hash-ref new i #f)) (values i (third r)))))
     (define-values (was is) (values (here now) (here want)))
     (define (state-at i)
       (define change (hash-ref new i))
       (list change (for*/list ([(key a b) (in-parallel letter-keys was is)]
                                [old (in-value (let ([said (assq key (third change))]) (if said (cdr said) (hash-ref b i #f))))]
                                #:unless (equal? old (hash-ref a i #f)))
                      (cons key old))))
     (with-each d
       (for*/hash ([l (in-list (content-lines now))]
                   #:when (line-id l)
                   [stretches (in-value (stretches-of new state-at (line-from l) (line-at l)))]
                   #:when (pair? stretches))
         (values (line-id l)
                 (lambda (p)
                   (for/fold ([p p]) ([s (in-list stretches)])
                     (define-values (change adjusted) (apply values (third s)))
                     (define (with-old r)
                       (define old (for/fold ([r r]) ([a (in-list adjusted)]) (struct-copy run r [rpr (formatted f p r (car a) (cdr a) (hash-has-key? in-table (line-at l)))])))
                       (struct-copy run r [rpr (changed-rpr (run-rpr r) (run-rpr old) (take change 2))]))
                     (struct-copy para p [kids (map-runs-in-kids (para-kids p) '() (- (first s) (line-from l)) (- (second s) (line-from l)) with-old)]))))))]))

(define (with-tracking d now want)
  (define (tracking? c) (pair? (hash-ref (content-by-key c) 'word-tracking '())))
  (if (eq? (tracking? now) (tracking? want)) d (with-track-revisions d (tracking? want))))

;; ---- comments ---------------------------------------------------------------------------------------

;; given: the text before anything was done to it. now has the words of `want`, and so the paragraphs that its comments stand in.
(define (with-comment-changes d given now want)
  (define (comments-of c) (for/hash ([(key ranges) (in-hash (content-by-key c))] #:when (and (pair? key) (eq? (car key) 'comment))) (values (cdr key) ranges)))
  (define-values (before after) (values (comments-of given) (comments-of want)))
  (define lines (list->vector (content-lines now)))
  (define (place at)
    (define l (vector-ref lines (min (line-index lines at) (sub1 (vector-length lines)))))
    (unless (line-id l) (cannot-write "a comment was put on a part that is only shown"))
    (cons (line-id l) (- at (line-from l))))
  (define (wanted id ranges) (comment-wanted id (lambda () (cons (place (first (first ranges))) (place (second (last ranges))))) (third (first ranges))))
  (define (said c) (for/hash ([(id ranges) (in-hash c)]) (values id (third (first ranges)))))
  (if (equal? (said before) (said after))
      d
      (with-comments d (hash-keys before) (for/list ([(id ranges) (in-hash after)]) (wanted id ranges)))))

;; ---- the words --------------------------------------------------------------------------------------

;; Lines that go together: `was` are the document's, and the last of them stays; `is` what is there now.
(struct group (was is))

(define (with-words d now want)
  (define changed
    (filter (lambda (g) (not (and (= 1 (length (group-was g)) (length (group-is g)))
                                  (let ([a (first (group-was g))] [b (first (group-is g))])
                                    (same-stretch? now (line-from a) (line-at a) want (line-from b) (line-at b))))))
            (groups now want)))
  (cond
    [(null? changed) d]
    [else
     (define paragraphs (for/hash ([p (in-list (all-paragraphs (docx-body d)))]) (values (para-id p) p)))
     (define used (used-paragraph-ids d))
     (define (new-id) (fresh-paragraph-id d used))
     ;; id -> the paragraphs in its place
     (define instead
       (for*/fold ([h (hash)]) ([g (in-list changed)])
         (define ids (map line-id (group-was g)))
         (define its (for/list ([id (in-list ids)]) (hash-ref paragraphs id)))
         (define new (edited its (edits now want g) new-id))
         (for/fold ([h h]) ([id (in-list ids)]) (hash-set h id (if (equal? id (last ids)) new '())))))
     (docx-with-body d (map-paragraphs (lambda (p) (hash-ref instead (para-id p) (list p))) (docx-body d)))]))

;; A line that the document has not is part of the paragraph that comes after it, as its text was; after the last one, of that. Where
;; paragraphs of the document are gone, they are in the group of the next that stays.
(define (groups now want)
  (define (stop) (cannot-write "a part of the document that is only shown was changed"))
  (define known (for/hash ([l (in-list (content-lines now))] #:when (line-id l)) (values (line-id l) #t)))
  (define (known? l) (and (line-id l) (hash-ref known (line-id l) #f)))
  (define-values (made left before)
    (for/fold ([made '()] [left (content-lines now)] [before '()]) ([l (in-list (content-lines want))])
      (cond
        [(known? l)
         (define-values (gone from) (splitf-at left (lambda (o) (and (line-id o) (not (equal? (line-id o) (line-id l)))))))
         (unless (and (pair? from) (line-id (first from))) (stop))
         (values (cons (group (append gone (list (first from))) (reverse (cons l before))) made) (rest from) '())]
        [(line-id l) (values made left (cons l before))]
        [(and (null? before) (pair? left) (not (line-id (first left)))
              (same-stretch? now (line-from (first left)) (line-at (first left)) want (line-from l) (line-at l)))
         (values made (rest left) '())]
        [else (stop)])))
  (unless (null? left) (stop))
  (reverse
   (cond [(null? before) made]
         [(or (null? made) (not (equal? (line-id (last (content-lines now))) (line-id (last (group-was (first made))))))) (stop)]
         [else (cons (group (group-was (first made)) (append (group-is (first made)) (reverse before))) (rest made))])))

;; What makes the one stretch into the other: (list from to string), in order, counted from the start of the group.
(define (edits now want g)
  (define-values (a0 a1) (values (line-from (first (group-was g))) (line-at (last (group-was g)))))
  (define-values (b0 b1) (values (line-from (first (group-is g))) (line-at (last (group-is g)))))
  (define script (diff (words now a0 a1) (words want b0 b1) #:key word-says #:most 1500))
  ;; a stretch that differs: from to in one, from to in the other
  (define stretches
    (if script
        (let-values ([(as bs) (values (list->vector (words now a0 a1)) (list->vector (words want b0 b1)))])
          (for/fold ([done '()] [open #f] [a a0] [b b0] #:result (reverse (if open (cons open done) done))) ([o (in-list script)])
            (case (first o)
              [(equal) (values (if open (cons open done) done) #f (word-to (vector-ref as (second o))) (word-to (vector-ref bs (third o))))]
              [(delete) (let ([a* (word-to (vector-ref as (second o)))])
                          (values done (if open (list* (first open) a* (cddr open)) (list a a* b b)) a* b))]
              [else (let ([b* (word-to (vector-ref bs (second o)))])
                      (values done (if open (list (first open) (second open) (third open) b*) (list a a b b*)) a b*))])))
        (list (list a0 a1 b0 b1))))
  (for*/list ([s (in-list stretches)]
              [t (in-value (apply trimmed now want s))]
              #:unless (and (= (first t) (second t)) (= (third t) (fourth t))))
    (list (- (first t) a0) (- (second t) a0) (substring (content-string want) (third t) (fourth t)))))

;; Without the letters that are the same at both ends, so that no more is replaced than was typed.
(define (trimmed now want a a* b b*)
  (define (same? i j) (same-stretch? now i (add1 i) want j (add1 j)))
  (define start (let loop ([k 0]) (if (and (< (+ a k) a*) (< (+ b k) b*) (same? (+ a k) (+ b k))) (loop (add1 k)) k)))
  (define end (let loop ([k 0]) (if (and (< (+ a start k) a*) (< (+ b start k) b*) (same? (- a* k 1) (- b* k 1))) (loop (add1 k)) k)))
  (list (+ a start) (- a* end) (+ b start) (- b* end)))

;; A run of letters and digits, or one other character. says: what is compared.
(struct word (says to))
(define (words c from to)
  (define s (content-string c))
  (define marks (content-marks c))
  (define (letter? i) (let ([ch (string-ref s i)]) (or (char-alphabetic? ch) (char-numeric? ch))))
  (let loop ([i from] [made '()])
    (cond
      [(>= i to) (reverse made)]
      [else
       (define mark (vector-ref marks i))
       (define end
         (if (letter? i)
             (let grow ([j (add1 i)]) (if (and (< j to) (letter? j) (equal? (vector-ref marks j) mark)) (grow (add1 j)) j))
             (add1 i)))
       (loop end (cons (word (cons (substring s i end) mark) end) made))])))

;; ---- paragraphs that are edited -----------------------------------------------------------------------

;; Neighbours as one text with a break between each two. From the last edit to the first, so that the places before stay right.
(define (edited paragraphs edits new-id)
  (for/fold ([ps paragraphs]) ([e (in-list (reverse edits))])
    (with-inserted (without ps (first e) (second e)) (first e) (third e) new-id)))

;; Which paragraph a place is in, and where in it.
(define (place-in ps at)
  (let loop ([ps ps] [i 0] [at at])
    (define length (paragraph-length (first ps)))
    (if (or (<= at length) (null? (rest ps))) (values i at) (loop (rest ps) (add1 i) (- at length 1)))))

(define (without-part p from to)
  (if (= from to) p (struct-copy para p [kids (delete-in-kids (para-kids p) '() from to (covered-fields (para-kids p) from to))])))
;; Of paragraphs that become one the last stays, as the break that is left is its. The marks in all of them stay, such as the one half of a bookmark
;; whose other half is outside.
(define (without ps from to)
  (define-values (i a) (place-in ps from))
  (define-values (j b) (place-in ps to))
  (define p (list-ref ps i))
  (define q (list-ref ps j))
  (define one
    (if (= i j)
        (without-part p a b)
        (let ([rest-of-q (without-part q 0 b)]
              [between (for/list ([m (in-list (drop (take ps j) (add1 i)))]) (para-kids (without-part m 0 (paragraph-length m))))])
          (struct-copy para rest-of-q [kids (append (para-kids (without-part p a (paragraph-length p))) (append* between) (para-kids rest-of-q))]))))
  (append (take ps i) (list one) (drop ps (add1 j))))

(define (with-inserted given at s new-id)
  (define-values (i a) (place-in given at))
  (define ps (if (string=? s "") given (list-update given i (lambda (p) (struct-copy para p [kids (apart (para-kids p) a)])))))
  (define-values (before from) (split-at ps i))
  (define (typed p s)
    (define-values (lead others) (if (zero? a) (split-at (para-kids p) (hidden-starts (para-kids p))) (values '() (para-kids p))))
    (if (string=? s "") p (struct-copy para p [kids (append lead (insert-into-kids others a (text->items s)))])))
  ;; from its last line to its first, each going in front of what was put in before it
  (define pieces (reverse (string-split s "\n" #:trim? #f)))
  (define made
    (if (null? pieces)
        (list (first from))
        (for/fold ([done (list (typed (first from) (first pieces)))]) ([piece (in-list (rest pieces))])
          (define-values (id paraId) (new-id))
          (define-values (one two) (call-with-values (lambda () (split-para (first done) a id paraId #:keep 'second)) (lambda (one two) (with-whole-marks one two (zero? a)))))
          (list* (typed one piece) two (rest done)))))
  (append before made (rest from)))

;; How many pieces at the beginning of a paragraph are to stay in front of what is typed there: those up to the last bookmark of a cross-reference or a table of
;; contents that begins there, as it is round the whole paragraph.
(define (hidden-starts kids)
  (for/fold ([n 0]) ([k (in-list (takef kids x?))] [i (in-naturals 1)])
    (if (whole-mark? k) i n)))
(define (whole-mark? k) (and (x? k) (eq? (x-name k) 'w:bookmarkStart) (regexp-match? #rx"^_(Ref|Toc)[0-9]" (x-attr k 'w:name ""))))
;; Such a bookmark stays round one paragraph when that is divided, or the words of the new one would be in each reference to it: round the first of the two, and round
;; the second when nothing is in front of it.
(define (with-whole-marks one two second?)
  (define-values (starts ends)
    (for*/lists (starts ends) ([s (in-list (para-kids one))] #:when (whole-mark? s)
                               [e (in-list (para-kids two))] #:when (and (x? e) (eq? (x-name e) 'w:bookmarkEnd) (equal? (x-attr e 'w:id) (x-attr s 'w:id))))
      (values s e)))
  (define (without-kids p gone) (filter (lambda (k) (not (memq k gone))) (para-kids p)))
  (cond [(null? starts) (values one two)]
        [second? (values (struct-copy para one [kids (without-kids one starts)]) (struct-copy para two [kids (append starts (para-kids two))]))]
        [else (values (struct-copy para one [kids (append (para-kids one) ends)]) (struct-copy para two [kids (without-kids two ends)]))]))

;; ---- links ------------------------------------------------------------------------------------------

;; Where the text has another link than the document. The colour and the line under it are characters' formatting like any.
(define (with-links d now want part)
  (define lines (list->vector (content-lines now)))
  (for*/fold ([d d]) ([r (in-list (differences now want 'link))]
                      [l (in-list (lines-in lines (first r) (second r)))] #:when (line-id l))
    (define-values (from to) (values (- (max (first r) (line-from l)) (line-from l)) (- (min (second r) (line-at l)) (line-from l))))
    (define to-place (and (third r) (regexp-match #rx"^#(.+)$" (third r))))
    (define-values (with-target attributes)
      (cond [(not (third r)) (values d #f)]
            [to-place (values d (list (cons 'w:anchor (second to-place)) '(w:history . "1")))]
            [else (define-values (d2 id) (with-link-rel d (third r) part)) (values d2 (list (cons 'r:id id) '(w:history . "1")))]))
    (with-each with-target
      (hash (line-id l) (lambda (p) (struct-copy para p [kids (linked (para-kids p) from to attributes)]))))))

;; The kids with from..to in a link of these attributes, or in none for #f. What cannot be in a link, such as a part of a field, is refused; to
;; take a link off, what is no link is let be. One that gets another address looks as before.
(define (linked kids from to attributes)
  (define-values (before rest _split?) (cut-kids kids '() from))
  (define-values (its after _split-too?) (cut-kids rest '() (- to from)))
  (define (link? k) (and (wrap? k) (eq? (wrap-name k) 'w:hyperlink)))
  (define (without-style k)
    (cond [(run? k) (struct-copy run k [rpr (set-rpr-property (run-rpr k) 'w:rStyle #f)])] [else k]))
  (define bare (append* (for/list ([k (in-list its)]) (cond [(not (link? k)) (list k)] [attributes (wrap-kids k)] [else (map without-style (wrap-kids k))]))))
  (define (can-be-in? k) (if (run? k) (extendable? k) (x? k)))
  (cond
    [(not attributes) (append (filled before) bare (filled after))]
    [(andmap can-be-in? bare) (append (filled before) (list (wrap 'w:hyperlink attributes bare)) (filled after))]
    [else (cannot-write "a link was put on words that cannot be in one")]))
;; Without a link that a cut left with nothing in it.
(define (filled kids) (filter (lambda (k) (not (and (wrap? k) (eq? (wrap-name k) 'w:hyperlink) (null? (wrap-kids k))))) kids))

(define (lines-in lines from to)
  (for/list ([l (in-vector lines (min (line-index lines from) (vector-length lines)))] #:break (>= (line-from l) to) #:when (< (max from (line-from l)) (min to (line-at l)))) l))

;; ---- how paragraphs and characters are formatted --------------------------------------------------------

;; from to and the value that is wanted, where the two differ.
(define (differences now want key)
  (define-values (as bs) (values (hash-ref (content-by-key now) key '()) (hash-ref (content-by-key want) key '())))
  (define edges (remove-duplicates (sort (append (map first as) (map second as) (map first bs) (map second bs)) <)))
  (define (go-to rs at) (dropf rs (lambda (r) (<= (second r) at))))
  (define (value-at rs at) (and (pair? rs) (<= (first (first rs)) at) (third (first rs))))
  (if (null? edges)
      '()
      (for/fold ([as as] [bs bs] [found '()] #:result (reverse found)) ([from (in-list edges)] [to (in-list (rest edges))])
        (define-values (as* bs*) (values (go-to as from) (go-to bs from)))
        (define v (value-at bs* from))
        (values as* bs* (if (equal? (value-at as* from) v) found (cons (list from to v) found))))))

(define (with-each d changes)          ; id -> (para -> para)
  (if (hash-empty? changes)
      d
      (docx-with-body d (replace-paragraphs (docx-body d) changes))))

(define (with-paragraphs d0 now want)
  ;; the styles and lists that a command took from looks.rkt, if the file has them not
  (define new-changes (changes-apart now want 'word-paragraph-was))
  (define (values-of key) (append (map third (hash-ref (content-by-key want) key '()))
                                  (for*/list ([v (in-hash-values new-changes)] [old (in-value (and (cdr v) (assq key (third (cdr v)))))] #:when (and old (cdr old))) (cdr old))))
  (define-values (d lists) (with-definitions d0 (filter string? (remove-duplicates (values-of 'word-style))) (remove-duplicates (map first (values-of 'word-number)))))
  (define f (docx-formatting d))
  (define (its c) (for/list ([key (in-list paragraph-properties)]) (places (content-by-key c) key)))
  (define-values (was is) (values (its now) (its want)))
  (define (number-of v) (and v (list (first v) (second v))))
  (with-each d
    (for*/hash ([l (in-list (content-lines now))]
                #:when (line-id l)
                [said (in-value (for/list ([h (in-list is)]) (hash-ref h (line-at l) #f)))]
                [says (in-value (for/list ([h (in-list was)]) (hash-ref h (line-at l) #f)))]
                [change (in-value (cdr (hash-ref new-changes (line-at l) '(#f . #f))))]
                #:unless (and (not change) (equal? (first said) (first says)) (equal? (number-of (second said)) (number-of (second says)))
                              (equal? (third said) (third says)) (not (fourth said)) (equal? (fifth said) (fifth says))))
      (define (made p said)
        ;; another style may bring a number or take one away, so with one the number is looked at too
        (define same-style? (equal? (first said) (first says)))
        (define p1 (if same-style? p (styled p (first said))))
        (define p2 (if (and same-style? (equal? (number-of (second said)) (number-of (second says)))) p1 (numbered f p1 (number-of (second said)) lists)))
        (define p3 (spaced (aligned f p2 (third said)) (fourth said)))
        (if (and same-style? (equal? (fifth said) (fifth says))) p3 (lined f p3 (fifth said))))
      (values (line-id l)
              (lambda (p)
                (define new (made p said))
                (cond [change (define old (for/list ([v (in-list said)] [key (in-list paragraph-properties)]) (let ([was (assq key (third change))]) (if was (cdr was) v))))
                              (changed-paragraph new (para-ppr (made p old)) (take change 2))]
                      [else new]))))))
(define paragraph-properties '(word-style word-number align word-spacing word-line-spacing))

(define (with-property p name value) (struct-copy para p [ppr (set-ppr-property (para-ppr p) name value)]))
(define (styled p id) (with-property p 'w:pStyle id))
(define (numbered f p number lists)
  (define (item name value) (x name (list (cons 'w:val value)) '()))
  (define (its-number p)
    (define format (paragraph-format f p))
    (define id (hash-ref format 'num-id #f))
    (and id (not (equal? id "0")) (list id (hash-ref format 'ilvl 0))))
  (cond
    [(equal? (its-number p) number) p]
    [number (with-property p 'w:numPr (x 'w:numPr '() (list (item 'w:ilvl (number->string (second number))) (item 'w:numId (hash-ref lists (first number) (first number))))))]
    [else
     (define bare (with-property p 'w:numPr #f))
     ;; one that its style gives is taken away with the list 0
     (if (not (its-number bare)) bare (with-property p 'w:numPr (x 'w:numPr '() (list (item 'w:numId "0")))))]))
(define (spaced p wanted)
  (define element (and (para-ppr p) (x-kid (para-ppr p) 'w:spacing)))
  (define (with attributes name automatic twips)
    (if twips
        (append (filter (lambda (a) (not (memq (car a) (list name automatic)))) attributes) (list (cons name (number->string twips))))
        attributes))
  (cond [wanted (with-property p 'w:spacing (with (with (if element (x-attrs element) '()) 'w:before 'w:beforeAutospacing (first wanted))
                                                  'w:after 'w:afterAutospacing (second wanted)))]
        [else p]))
;; How far apart its lines are, (list number rule) as the text has it. The space round the paragraph is in the same element, and stays.
(define (lined f p wanted)
  (define (its p) (let ([format (paragraph-format f p)]) (and (hash-ref format 'line #f) (list (hash-ref format 'line) (hash-ref format 'line-rule "auto")))))
  (define element (and (para-ppr p) (x-kid (para-ppr p) 'w:spacing)))
  (define others (if element (filter (lambda (a) (not (memq (car a) '(w:line w:lineRule)))) (x-attrs element)) '()))
  (define bare (with-property p 'w:spacing (and (pair? others) others)))
  (cond [(equal? (its p) wanted) p]
        [(equal? (its bare) wanted) bare]
        [else (define-values (line rule) (if wanted (values (first wanted) (second wanted)) (values 240 "auto")))
              (with-property p 'w:spacing (append others (list (cons 'w:line (number->string line)) (cons 'w:lineRule rule))))]))
(define (aligned f p wanted)
  (define (its p) (alignment (hash-ref (paragraph-format f p) 'jc #f)))
  (define bare (with-property p 'w:jc #f))
  (cond [(equal? (its p) wanted) p]
        [(equal? (its bare) wanted) bare]
        [else (with-property p 'w:jc (case wanted [(center) "center"] [(end) "right"] [(justify) "both"] [else "left"]))]))

;; Where the text says another language than the document. Where it says none, as of words from elsewhere, they keep the one that they came to in the file.
(define (languages-apart now want) (filter third (differences now want 'word-language)))
;; What of from..to is in none of these, (from . to) each and in order.
(define (outside from to stretches)
  (define-values (left at)
    (for/fold ([left '()] [at from]) ([s (in-list stretches)] #:when (and (> (cdr s) at) (< (car s) to)))
      (values (if (< at (car s)) (cons (cons at (car s)) left) left) (cdr s))))
  (reverse (if (< at to) (cons (cons at to) left) left)))

(define (with-characters d now want)
  (define f (docx-formatting d))
  (define in-table (places (content-by-key now) 'ends))
  (define lines (list->vector (content-lines now)))
  ;; It is also said of the ends of paragraphs, since what is typed in an empty one has the language of that. What was put back has it already (with-answers).
  (define restored (map (lambda (r) (cons (first r) (second r))) (hash-ref (content-by-key want) 'word-restored '())))
  (define language (for*/list ([r (in-list (languages-apart now want))] [s (in-list (outside (first r) (second r) restored))]) (list (car s) (cdr s) (third r))))
  (define of-breaks
    (for*/hash ([l (in-vector lines)] #:when (line-id l) [r (in-value (and (pair? language) (findf (lambda (r) (and (<= (first r) (line-at l)) (< (line-at l) (second r)))) language)))] #:when r)
      (values (line-id l) (list (third r) (hash-has-key? in-table (line-at l))))))
  ;; id -> (list from to key value table?) each, in the paragraph's own places
  (define found
    (for*/fold ([found (hash)]) ([key (in-list (cons 'word-language letter-keys))] [r (in-list (if (eq? key 'word-language) language (differences now want key)))])
      (let loop ([i (line-index lines (first r))] [found found])
        (define l (and (< i (vector-length lines)) (vector-ref lines i)))
        (cond
          [(or (not l) (>= (line-from l) (second r))) found]
          [else
           (define-values (from to) (values (max (first r) (line-from l)) (min (second r) (line-at l))))
           (loop (add1 i)
                 (if (and (line-id l) (< from to))
                     (hash-update found (line-id l)
                                  (lambda (its) (cons (list (- from (line-from l)) (- to (line-from l)) key (third r) (hash-has-key? in-table (line-at l))) its)) '())
                     found))]))))
  (define (with-break p its)
    (define mark (run '() (and (para-ppr p) (x-kid (para-ppr p) 'w:rPr)) '()))
    (with-property p 'w:rPr (formatted f p mark 'word-language (first its) (second its))))
  (with-each d
    (for/hash ([id (in-list (remove-duplicates (append (hash-keys found) (hash-keys of-breaks))))])
      (define its (hash-ref found id '()))
      (define of-break (hash-ref of-breaks id #f))
      (values id (lambda (p)
                   (for/fold ([p (if of-break (with-break p of-break) p)]) ([c (in-list its)])
                     (define (change r) (struct-copy run r [rpr (formatted f p r (third c) (fourth c) (fifth c))]))
                     (struct-copy para p [kids (map-runs-in-kids (para-kids p) '() (first c) (second c) change)])))))))
;; The line that a place is in.
(define (line-index lines place)
  (let loop ([low 0] [high (vector-length lines)])
    (cond [(>= low high) low]
          [else (define middle (quotient (+ low high) 2))
                (if (< (line-at (vector-ref lines middle)) place) (loop (add1 middle) high) (loop low middle))])))

;; A run's properties with one of the text's keys as it is wanted. When the run is so by its styles alone, nothing is said of it. What
;; a table's style says is not known here, so in a table it is always said.
(define (formatted f p r key wanted in-table?)
  (define bare (without-key (run-rpr r) key))
  (define (effective rpr)
    (define found (assq key (run-properties (run-format f p (struct-copy run r [rpr rpr])))))
    (and found (cdr found)))
  (define said (if (and (not in-table?) (equal? (effective bare) wanted)) bare (with-key bare key wanted)))
  ;; a style may say that the spelling of its words is not to be checked
  (if (and (eq? key 'word-language) (string? wanted) (eq? (effective said) 'none)) (set-rpr-property said 'w:noProof "0") said))

(define (set-all rpr . names-and-values)
  (let loop ([rpr rpr] [l names-and-values])
    (if (null? l) rpr (loop (set-rpr-property rpr (first l) (second l)) (cddr l)))))
(define (without-key rpr key)
  (case key
    [(bold) (set-all rpr 'w:b #f 'w:bCs #f)]
    [(italic) (set-all rpr 'w:i #f 'w:iCs #f)]
    [(underline) (set-all rpr 'w:u #f)]
    [(strike) (set-all rpr 'w:strike #f 'w:dstrike #f)]
    [(word-font) (with-fonts rpr '())]
    [(word-size) (set-all rpr 'w:sz #f 'w:szCs #f)]
    [(word-color) (set-all rpr 'w:color #f)]
    [(word-highlight) (set-all rpr 'w:highlight #f 'w:shd #f)]
    [(word-caps) (set-all rpr 'w:caps #f 'w:smallCaps #f)]
    [(word-position) (set-all rpr 'w:vertAlign #f)]
    [(word-hidden) (set-all rpr 'w:vanish #f)]
    [(word-language) (with-language (set-all rpr 'w:noProof #f) #f)]))
(define (with-key rpr key v)
  (define on (if v #t "0"))
  (define (digits hex) (string-upcase (substring hex 1)))
  (case key
    ;; twice, as Word does: the second is for letters that run from the right
    [(bold) (set-all rpr 'w:b on 'w:bCs on)]
    [(italic) (set-all rpr 'w:i on 'w:iCs on)]
    [(underline) (set-all rpr 'w:u (if v "single" "none"))]
    [(strike) (if v (set-all rpr 'w:strike #t) (set-all rpr 'w:strike "0" 'w:dstrike "0"))]
    [(word-font) (if v (with-fonts rpr (list (cons 'w:ascii v) (cons 'w:hAnsi v) (cons 'w:cs v))) rpr)]
    [(word-size) (if v (let ([halves (number->string (round (* 2 v)))]) (set-all rpr 'w:sz halves 'w:szCs halves)) rpr)]
    [(word-color) (set-all rpr 'w:color (if v (digits v) "auto"))]
    [(word-highlight)
     (define name (and v (for/first ([(name hex) (in-hash highlights)] #:when (equal? hex v)) name)))
     (cond [name (set-all rpr 'w:highlight name)]
           [v (set-all rpr 'w:shd (list '(w:val . "clear") '(w:color . "auto") (cons 'w:fill (digits v))))]
           [else (set-all rpr 'w:highlight "none" 'w:shd '((w:val . "clear") (w:color . "auto") (w:fill . "auto")))])]
    [(word-caps) (set-all rpr 'w:caps (if (eq? v 'all) #t "0") 'w:smallCaps (if (eq? v 'small) #t "0"))]
    [(word-position) (set-all rpr 'w:vertAlign (case v [(super) "superscript"] [(sub) "subscript"] [else "baseline"]))]
    [(word-hidden) (set-all rpr 'w:vanish on)]
    [(word-language) (if (eq? v 'none) (set-all rpr 'w:noProof #t) (with-language rpr v))]))

;; The language of Latin letters and those like them. Those that the run names for others, such as Chinese, are kept.
(define (with-language rpr tag)
  (define element (and rpr (x-kid rpr 'w:lang)))
  (define others (if element (filter (lambda (a) (not (eq? (car a) 'w:val))) (x-attrs element)) '()))
  (define all (if tag (cons (cons 'w:val tag) others) others))
  (set-rpr-property rpr 'w:lang (and (pair? all) all)))

;; The fonts for the scripts that the text has one for, with those that the run names for others kept.
(define own-fonts '(w:ascii w:hAnsi w:cs w:asciiTheme w:hAnsiTheme w:cstheme))
(define (with-fonts rpr attributes)
  (define element (and rpr (x-kid rpr 'w:rFonts)))
  (define others (if element (filter (lambda (a) (not (memq (car a) own-fonts))) (x-attrs element)) '()))
  (define all (append attributes others))
  (set-rpr-property rpr 'w:rFonts (and (pair? all) all)))
