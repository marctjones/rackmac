#lang racket/base
;; A workbook as a document: the bytes of its file and the changes since, newest first (changes.rkt). So a value is small, and Undo is the value of before. What the
;; changes make of it, a state, is kept for the newest ones and worked out again for the others.
;;
;; A change is written into the parts of the file that it is about, and all else stays as it is, whether Rackmac knows it or not. The same parts are what shows.
(require racket/contract/base racket/list racket/string
         (only-in "../rackmac-docx/author-marks.rkt" asks-for-reading has-password marked-final office-file-final?)
         (only-in "../rackmac-docx/office-file.rkt" office-file? office-part office-part-names part-key office-relations office-tree first-named)
         (only-in "../rackmac-docx/package.rkt" package->bytes package-names package-ref package-set package-without part-name pkg pkg-parts read-package)
         (only-in "../rackmac-docx/signature.rkt" office-file-signed? package-without-signature)
         (only-in "../rackmac-docx/xml.rkt" x-attr) "calculate.rkt" "changes.rkt" "comments.rkt" "formula.rkt" "leftovers.rkt" "moved-parts.rkt" "new-chart.rkt" "tail.rkt" "number-format.rkt" "new-comment.rkt" "part-xml.rkt" "copied-sheet.rkt" "allowed.rkt" "file-filter.rkt" (only-in "values.rkt" place zone? zone-sheet zone-top zone-left zone-bottom zone-right) "parse-formula.rkt" "references.rkt" "sheet-xml.rkt" "sheet.rkt"
         "styles-xml.rkt" "typed-value.rkt" "xlsx.rkt")
(provide
 (contract-out
  [workbook? (-> any/c boolean?)]
  [workbook-names (-> workbook? (listof string?))]       ; of the sheets that show
  [open-workbook (-> bytes? workbook?)]                  ; or exn:fail:user
  [read-sheets (->* (workbook?) (#:most-cells exact-positive-integer?) (listof sheet?))]
  [workbook-ready? (-> workbook? boolean?)]              ; whether read-sheets is quick, as its state is there
  ;; The workbook after a change of the sheet with this name; exn:fail:user says in words for the person why it cannot be made.
  ;; follow-protection?: whether a sheet that its author protected refuses what is not left open.
  [workbook-changed (->* (workbook? string? change/c) (#:follow-protection? boolean?) workbook?)]
  [workbook-asks (-> workbook? (listof string?))]        ; what its author asks of others for the whole file, in sentences
  [workbook-sheets-locked? (-> workbook? boolean?)]      ; whether its author asks that no sheet is added, named, moved or taken away
  ;; What was typed in cells between the first two of them, or taken back, done to the third, which was made of the first by what was typed in other cells. #f when it
  ;; was something else that was done, or in the same cells.
  [workbook-moved (-> workbook? workbook? workbook? (or/c #f workbook?))]
  ;; The cells that differ between two of one file, (list sheet row column) each, when only cells were typed in from the one to the other. Else #f.
  [workbook-cells-between (-> workbook? workbook? (or/c #f (listof (list/c string? exact-nonnegative-integer? exact-nonnegative-integer?))))]
  [workbook-signed? (-> workbook? boolean?)]             ; a changed one is written without its signature
  [workbook-bytes (-> workbook? bytes?)]))               ; its file; the bytes that were read when nothing is changed

;; tabs: the names of those that show. steps: (cons sheet's-name change). Two are equal when their files and changes are.
(struct workbook (file tabs steps) #:transparent)
(define workbook-names workbook-tabs)

;; parts: name -> the bytes of those that are changed. sheets: index -> the sheet-xml of those whose cells are. shown: a promise of the sheets as they show.
(struct state (parts contents xml [shown #:mutable]))

(define (open-workbook bytes)
  (define file (bytes->immutable-bytes bytes))
  (workbook file (map tab-name (filter tab-shown? (book-file-tabs (open-book file)))) '()))
(define (book-of w st) (open-book (workbook-file w) (state-parts st)))

;; ---- states -----------------------------------------------------------------------------------------

(define kept 40)
(define milestone 25)       ; each such one is kept as long as its workbook is, so that Undo never works out more than so many again
(define states (make-weak-hasheq))      ; steps, or the file's bytes when there are none -> a weak box or an ephemeron
;; The newest of each workbook that somebody has, by its file's bytes, so that a closed one is not kept: all of a large sheet is in a state.
(define recent (make-weak-hasheq))      ; the file's bytes -> an ephemeron with up to `kept` states, the newest first
(define (key-of w) (if (null? (workbook-steps w)) (workbook-file w) (workbook-steps w)))
(define (kept-state w)
  (define k (hash-ref states (key-of w) #f))
  (cond [(ephemeron? k) (ephemeron-value k)] [k (weak-box-value k)] [else #f]))
(define (keep-state! w st)
  (define k (key-of w))
  (hash-set! states k (if (zero? (remainder (length (workbook-steps w)) milestone)) (make-ephemeron k st) (make-weak-box st)))
  (define file (workbook-file w))
  (define its (let ([e (hash-ref recent file #f)]) (or (and e (ephemeron-value e)) '())))
  (hash-set! recent file (make-ephemeron file (cons st (if (>= (length its) kept) (take its (sub1 kept)) its))))
  st)
(define (workbook-ready? w) (let ([st (kept-state w)]) (and st (state-shown st) #t)))

(define (state-of w)
  (or (kept-state w)
      (keep-state! w (cond [(null? (workbook-steps w)) (state (hash) (read-contents (open-book (workbook-file w))) (hasheqv) #f)]
                           [else (define before (struct-copy workbook w [steps (cdr (workbook-steps w))]))
                                 (stepped w (state-of before) (car (workbook-steps w)))]))))
(define (read-sheets w #:most-cells [most #f])
  (cond
    [most (let ([b (open-book (workbook-file w))]) (shown-sheets b (read-contents b #:most-cells most) (workbook-file w)))]
    [else
     (define st (state-of w))
     (or (state-shown st)
         (let* ([copies (and (pair? (workbook-steps w)) (copies-that-stay (workbook-file w)))]
                [b (book-of w st)]
                [whole (for/list ([t (in-list (book-file-tabs b))] [s (in-vector (contents-sheets (state-contents st)))] [i (in-naturals)] #:when (tab-shown? t))
                         (struct-copy sheet s [filters (filters-of b st i)] [tables (tables-on st i)]))]
                [shown (for/list ([s (in-list (shown-sheets b (state-contents st) (workbook-file w)))] [(t i) (in-parallel (filter tab-shown? (book-file-tabs b)) (indexes-where (book-file-tabs b) tab-shown?))] [all (in-list whole)])
                         (struct-copy sheet s [filters (sheet-filters all)] [tables (sheet-tables all)] [whole all] [rulebook (rulebook-of b st i)]
                                      [comments (if (tab-path t) (read-comments (book-file-file b) (tab-path t) (book-file-path b)) '())]
                                      [notes (if copies (append (sheet-notes s) (list copies)) (sheet-notes s))]))]) (set-state-shown! st shown) shown))]))

(define (workbook-changed w name change #:follow-protection? [follow? #f])
  (define before (state-of w))
  (define step (cons name change))
  (define after (parameterize ([follows-protection? follow?]) (stepped w before step)))
  (define tabs (if (memq (car change) '(add-sheet rename-sheet delete-sheet move-sheet copy-sheet)) (map tab-name (filter tab-shown? (book-file-tabs (book-of w after)))) (workbook-tabs w)))
  (define now (struct-copy workbook w [steps (cons step (workbook-steps w))] [tabs tabs]))
  (keep-state! now after)
  now)


;; Only while a change is made: what was once done is done again whatever the person wants by then.
(define follows-protection? (make-parameter #f))

;; ---- two changes of one workbook --------------------------------------------------------------------

;; What was done from a to b, oldest first, and what was taken back before that, newest first; #f when they are of two files.
(define (steps-between a b)
  (cond
    [(not (eq? (workbook-file a) (workbook-file b))) (values #f #f)]
    [else
     (define-values (as bs) (values (workbook-steps a) (workbook-steps b)))
     (define n (min (length as) (length bs)))
     (define shared (let loop ([x (list-tail as (- (length as) n))] [y (list-tail bs (- (length bs) n))]) (if (eq? x y) x (loop (cdr x) (cdr y)))))
     (define (newer steps) (take steps (- (length steps) (length shared))))
     (values (reverse (newer bs)) (newer as))]))
(define (workbook-cells-between a b)
  (define-values (done undone) (steps-between a b))
  (define all (and done (append undone done)))
  (and all (andmap (lambda (s) (eq? (cadr s) 'cells)) all)
       (remove-duplicates (for*/list ([s (in-list all)] [c (in-list (caddr s))]) (list (car s) (first c) (second c))))))

(define (workbook-moved before after over)
  (define-values (its others) (values (workbook-cells-between before after) (workbook-cells-between before over)))
  (cond
    [(not (and its others)) #f]
    [(null? others) after]
    [(let ([there (for/hash ([p (in-list others)]) (values p #t))]) (ormap (lambda (p) (hash-ref there p #f)) its)) #f]
    [else
     (define (sheet-in w name) (let ([s (findf (lambda (s) (string=? (sheet-name s) name)) (read-sheets w))]) (and s (or (sheet-whole s) s))))
     (define names (remove-duplicates (map first its)))
     (define made
       (for/fold ([w over]) ([name (in-list names)])
         (define s (sheet-in after name))
         (workbook-changed w name (list 'cells (for/list ([p (in-list its)] #:when (string=? (first p) name)) (list (second p) (third p) (text-to-edit s (second p) (third p))))))))
     ;; What is typed may become another value than there was, such as 7 for the text 007. Then it is not done.
     (define (what w p) (let ([c (cell-at (sheet-in w (first p)) (second p) (third p))]) (and c (if (cell-formula c) (formula->string (cell-formula c)) (cell-value c)))))
     (and (for/and ([p (in-list its)]) (equal? (what made p) (what after p))) made)]))

;; ---- a change ---------------------------------------------------------------------------------------

(define (refuse words) (raise-user-error words))
(define (stepped w st step)
  (case (cadr step)
    [(add-sheet) (check-sheets w st) (sheet-added w st (caddr step))]
    [(rename-sheet) (sheet-named-again w st (car step) (caddr step))]
    [(delete-sheet) (sheet-deleted w st (car step))]
    [(copy-sheet) (sheet-copied w st (car step) (caddr step))]
    [(move-sheet) (sheet-moved w st (car step) (caddr step))]
    [else (sheet-changed w st step)]))
(define (sheet-changed w st step)
  (define b (book-of w st))
  (define i (index-where (book-file-tabs b) (lambda (t) (and (tab-shown? t) (string=? (tab-name t) (car step))))))
  (unless i (refuse "This sheet is not in the file."))
  (unless (contents-whole? (state-contents st)) (refuse "This file has more cells than Rackmac can change."))
  (unless (eq? (tab-kind (list-ref (book-file-tabs b) i)) 'sheet) (refuse "This sheet is a chart and has no cells."))
  (define with (with-xml w st i))
  (when (and (follows-protection?) (regexp-match? #px#"<(?:[^:<> /]+:)?sheetProtection\\s[^>]*\\bsheet=[\"'](?:1|true)[\"']" (sheet-xml-tail (hash-ref (state-xml with) i))))
    (check-open w with i (cdr step)))
  (changed w with i (cdr step)))

;; A protected sheet takes what is typed in the cells that it leaves open, as a form does, and nothing else.
(define (check-open w st i change)
  (define name (tab-name (list-ref (book-file-tabs (book-of w st)) i)))
  (unless (eq? (car change) 'cells) (refuse (format "The sheet ~a is protected. Turn the protection off in Excel to change it." name)))
  (define b (book-of w st))
  (define path (styles-path b))
  (define open (for/hasheqv ([s (in-list (open-styles (or (and path (office-part (book-file-file b) path max-large)) #"")))]) (values s #t)))
  (define style-at (styles-in st i))
  (for ([t (in-list (cadr change))] #:unless (hash-ref open (style-at (first t) (second t)) #f))
    (refuse (format "The sheet ~a is protected, and cell ~a~a is locked. Only the cells that it leaves open can be changed." name (column->letters (second t)) (add1 (first t))))))

;; With the bytes of a sheet ready to be changed.
(define (with-xml w st i)
  (cond
    [(hash-ref (state-xml st) i #f) st]
    [else
     (define b (book-of w st))
     (define bytes (office-part (book-file-file b) (tab-path (list-ref (book-file-tabs b) i)) max-large))
     (unless bytes (refuse "This sheet is missing from the file."))
     (struct-copy state st [xml (hash-set (state-xml st) i (bytes->sheet-xml bytes))] [shown #f])]))
;; Cells may share a formula, whose text only the first of them has. Those that shared? says, of the formula's number, get a text of their own: the ones
;; whose first cell changes, or all when cells move.
(define (unshared st i [shared? (lambda (_) #t)])
  (define sx (hash-ref (state-xml st) i))
  (define s (sheet-of st i))
  (define (sharing? c) (let-values ([(number _holds?) (cell-xml-shares c)]) (and number (shared? number))))
  (define (its-own r)
    (if (and (regexp-match? #rx#"t=[\"']shared[\"']" (row-xml-bytes r)) (ormap sharing? (row-cells r)))
        (row-with sx r (row-xml-number r)
                  (lambda (cells)
                    (for/list ([c (in-list cells)])
                      (define its (and (sharing? c) (cell-at s (row-xml-number r) (cell-xml-column c))))
                      (if (and its (cell-formula its)) (cell-xml-unshared c (formula->string (cell-formula its))) c))))
        r))
  (struct-copy state st [xml (hash-set (state-xml st) i (struct-copy sheet-xml sx [rows (vector-map-all its-own (sheet-xml-rows sx))]))]))
;; For cells that are about to be replaced.
(define (unshared-at st i places)      ; places: (list row column more ...)
  (define by-row (for/fold ([h (hasheqv)]) ([p (in-list places)]) (hash-update h (first p) (lambda (cs) (cons (second p) cs)) '())))
  (define numbers
    (for*/hash ([r (in-vector (sheet-xml-rows (hash-ref (state-xml st) i)))] [columns (in-value (hash-ref by-row (row-xml-number r) #f))]
                #:when (and columns (regexp-match? #rx#"t=[\"']shared[\"']" (row-xml-bytes r)))
                [c (in-list (row-cells r))] #:when (memv (cell-xml-column c) columns)
                [number (in-value (let-values ([(number holds?) (cell-xml-shares c)]) (and holds? number)))] #:when number)
      (values number #t)))
  (if (hash-empty? numbers) st (unshared st i (lambda (n) (hash-ref numbers n #f)))))
(define (vector-map-all f v) (for/vector #:length (vector-length v) ([x (in-vector v)]) (f x)))

(define (changed w st i change)
  (case (car change)
    [(all) (for/fold ([st st]) ([c (in-list (cdr change))]) (changed w st i c))]
    [(on) (sheet-changed w st (cons (cadr change) (caddr change)))]
    [(cells) (allowed-only w (rows-fitted (cells-typed w st i (cadr change)) i (cadr change)) i (cadr change))]
    [(copies) (cells-copied w st i (cadr change))]
    [(order-rows) (apply rows-ordered w st i (cdr change))]
    [(look) (cells-looked w st i (cadr change) (caddr change))]
    [(add-chart) (apply chart-added w st i (cdr change))]
    [(widths) (columns-sized st i (cadr change))]
    [(merge) (cells-merged st i (cadr change))]
    [(unmerge) (cells-unmerged st i (cadr change))]
    [(hide-rows) (rows-hidden w st i (cadr change))]
    [(hide-columns) (with-columns-hidden st i (cadr change))]
    [(show-hidden) (all-shown w st i)]
    [(filter) (apply filtered-in-file w st i (cdr change))]
    [(freeze) (rows-frozen st i (cadr change))]
    [(comment) (apply comment-added w st i (cdr change))]
    [(delete-comment) (comment-deleted w st i (cadr change) (caddr change))]
    [(delete-chart) (chart-deleted w st i (cadr change))]
    [else (moved-about w st i change)]))
(define (sheet-of st i) (vector-ref (contents-sheets (state-contents st)) i))

;; The state with other cells. cells: (list row column cell bytes): the cell-xml when it is there already, or #f to write the cell. A cell of #f is none.
;; Then what hangs on them is worked out again.
(define (with-new-cells w st i cells)
  (define put (cells-put w (unshared-at st i cells) (for/list ([c (in-list cells)]) (cons i c))))
  (worked-out w put (for/list ([c (in-list cells)]) (list i (first c) (second c)))))
(define (worked-out w st places)
  (define results (worked-out-again (book-of w st) (state-contents (for/fold ([now st]) ([i (in-hash-keys (state-xml st))]) (with-own-filter now i))) places))
  (define with (for/fold ([st st]) ([i (in-list (remove-duplicates (map first results)))]) (with-xml w st i)))
  (cells-put w with
             (for/list ([r (in-list results)])
               (define-values (i row column v) (apply values r))
               (define old (cell-at (sheet-of st i) row column))
               (define now (cell column v (if old (cell-style old) 0) (and old (cell-formula old))))
               ;; the formula stays as it is written; of an array formula of several cells nothing is written but that its values are not known
               (list i row column now (cond [(or (not v) (eq? v '?) (and old (spread? (cell-formula old)) (not (one-cell? (cell-formula old))))) 'no-value] [(and old (cell-formula old)) 'value] [else #f])))))

(define (cells-put w st all)
  (define by-sheet (for/fold ([h (hasheqv)]) ([c (in-list all)]) (hash-update h (car c) (lambda (its) (cons (cdr c) its)) '())))
  (for/fold ([st st]) ([(i its) (in-hash by-sheet)])
    (define by-row (for/fold ([h (hasheqv)]) ([c (in-list its)]) (hash-update h (first c) (lambda (row) (hash-set row (second c) (cddr c))) (hasheqv))))
    (define sx (hash-ref (state-xml st) i))
    (define (new-xml row column old c bytes)
      (cond [(eq? bytes 'no-value) (and old (cell-xml-without-value old))]
            [(eq? bytes 'value) (cell-xml-with-value (sheet-xml-prefix sx) old (cell-value c))]
            [bytes bytes]
            [else (and c (cell->xml (sheet-xml-prefix sx) row c))]))
    (define (row-now r number)
      (define changes (sort (hash->list (hash-ref by-row number)) < #:key car))
      (row-with sx r number
                (lambda (cells)
                  (let next ([old cells] [new changes] [out '()])
                    (cond
                      [(null? new) (append (reverse out) old)]
                      [(and (pair? old) (< (cell-xml-column (car old)) (caar new))) (next (cdr old) new (cons (car old) out))]
                      [else
                       (define same (and (pair? old) (= (cell-xml-column (car old)) (caar new)) (car old)))
                       (define made (new-xml number (caar new) same (cadar new) (caddar new)))
                       (next (if same (cdr old) old) (cdr new) (if made (cons made out) out))])))))
    (define rows
      (let next ([old (vector->list (sheet-xml-rows sx))] [new (sort (hash-keys by-row) <)] [out '()])
        (cond
          [(null? new) (append (reverse out) old)]
          [(and (pair? old) (< (row-xml-number (car old)) (car new))) (next (cdr old) new (cons (car old) out))]
          [(and (pair? old) (= (row-xml-number (car old)) (car new))) (next (cdr old) (cdr new) (cons (row-now (car old) (car new)) out))]
          [else (define made (row-now #f (car new))) (next old (cdr new) (if (row-empty? made) out (cons made out)))])))
    (define c (state-contents st))
    (define s
      (with-cells (sheet-of st i)
        (for/hasheqv ([(row its) (in-hash by-row)])
          (values row (for/hasheqv ([(column c) (in-hash its)]) (values column (and (car c) (or (cell-value (car c)) (cell-formula (car c)) (positive? (cell-style (car c)))) (car c))))))))
    (struct-copy state st [xml (hash-set (state-xml st) i (struct-copy sheet-xml sx [rows (list->vector rows)]))] [contents (with-sheet c i s)] [shown #f])))
(define (with-sheet c i s)
  (define all (vector-copy-of (contents-sheets c)))
  (vector-set! all i s)
  (struct-copy contents c [sheets all]))
(define (vector-copy-of v) (vector-map-all values v))

;; ---- cells ------------------------------------------------------------------------------------------

;; The style of a place, as a procedure of its row and column. A sheet leaves out an empty cell that looks like nothing, but what is typed there has its format.
(define (styles-in st i)
  (define s (sheet-of st i))
  (define rows (for/hasheqv ([r (in-vector (sheet-xml-rows (hash-ref (state-xml st) i)))]) (values (row-xml-number r) r)))
  (define known (make-hasheqv))
  (lambda (row column)
    (define its (hash-ref! known row (lambda () (let ([r (hash-ref rows row #f)]) (if r (for/hasheqv ([c (in-list (row-cells r))]) (values (cell-xml-column c) (cell-xml-style c))) (hasheqv))))))
    (hash-ref its column (lambda () (hash-ref (sheet-row-looks s) row (lambda () (hash-ref (sheet-column-looks s) column 0)))))))
(define array-words "This cell is part of an array formula, which can only be changed in Excel.")
;; Whether a place is in what an array formula fills.
(define (spreads-in s #:several? [several? #f])      ; several?: only those with more than one cell
  (define all
    (for*/list ([l (in-vector (sheet-lines s))] [c (in-vector (line-cells l))] #:when (and (spread? (cell-formula c)) (not (and several? (one-cell? (cell-formula c))))))
      (define m (regexp-match #rx"^([^:]+):?(.*)$" (spread-range (cell-formula c))))
      (define a (or (and m (parse-place (cadr m))) (cons (line-row l) (cell-column c))))
      (cons a (or (and m (parse-place (caddr m))) a))))
  (lambda (top left bottom right)
    (for/or ([a (in-list all)]) (and (<= (caar a) bottom) (<= top (cadr a)) (<= (cdar a) right) (<= left (cddr a))))))

(define (cells-typed w st i typed)
  (define array? (spreads-in (sheet-of st i) #:several? #t))
  (define style-at (styles-in st i))
  (define names (for/hash ([t (in-list (book-file-tabs (book-of w st)))]) (values (string-foldcase (tab-name t)) #t)))
  (define-values (with cells)
    (for/fold ([st st] [cells '()]) ([t (in-list typed)])
      (define-values (row column text) (apply values t))
      (when (array? row column row column) (refuse array-words))
      (define s (sheet-of st i))
      (define style (style-at row column))
      (define looks (sheet-looks s))
      (define its-look (if (< style (vector-length looks)) (vector-ref looks style) plain-look))
      (define-values (value formula code) (typed-value text (look-format its-look) #:date1904? (sheet-date1904? s)))
      (when formula
        (for ([p (in-list (formula-pieces formula))] #:when (reference? p))
          (define name (reference-sheet-name p))
          (when (and (string? name) (not (hash-ref names (string-foldcase name) #f))) (refuse (format "There is no sheet named ~a." name)))))
      (define-values (st* style*) (if code (with-style w st style (list 'format code)) (values st style)))
      (values st* (cons (list row column (cell column value style* formula) #f) cells))))
  (define named (headings-typed w with i cells))
  (columns-fitted (with-new-cells w named i cells) i cells))

;; A date or a number that does not fit is shown as ### by other programs, so its column gets wider, as in Excel.
(define widest 30)      ; characters
(define (columns-fitted st i cells)
  (define s (sheet-of st i))
  (define (width c) (pixels->width (hash-ref (sheet-widths s) c (sheet-width s))))
  (define wanted
    (for*/fold ([wanted (hasheqv)]) ([c (in-list cells)] [now (in-value (cell-at s (first c) (second c)))] #:when (and now (real? (cell-value now))))
      (define size (string-length (cell-text s (first c) (second c))))
      (if (> (+ size 1) (width (second c))) (hash-update wanted (second c) (lambda (w) (max w (min widest (+ size 2)))) 0) wanted)))
  (with-widths st i wanted #f))
(define (columns-sized st i widths) (with-widths st i (for/hasheqv ([w (in-list widths)]) (values (car w) (pixels->width (cdr w)))) #t))
(define (with-widths st i wanted all?)
  (define s (sheet-of st i))
  (define sx (hash-ref (state-xml st) i))
  (define-values (head wider) (if (hash-empty? wanted) (values #f '()) (columns-widened (sheet-xml-head sx) (sheet-xml-prefix sx) wanted all?)))
  (cond
    [(null? wider) st]
    [else
     (define widths (for/fold ([all (sheet-widths s)]) ([c (in-list wider)]) (hash-set all c (width->pixels (hash-ref wanted c)))))
     (struct-copy state st [xml (hash-set (state-xml st) i (struct-copy sheet-xml sx [head head]))]
                  [contents (with-sheet (state-contents st) i (struct-copy sheet s [widths widths]))] [shown #f])]))

(define (styles-path b) (let ([r (for/first ([r (in-hash-values (book-file-relations b))] #:when (string=? (car r) "styles")) r)]) (and r (cdr r))))
;; The state with a style that is like this one but for something, and that style.
(define (with-style w st style asked)
  (define b (book-of w st))
  (define path (styles-path b))
  (define bytes (office-part (book-file-file b) path max-large))
  (define its (if (and bytes (eq? (car asked) 'decimals)) (list 'format (code-with-decimals (style-code bytes style) (cadr asked) (caddr asked))) asked))
  (define-values (now new) (if bytes (style-with bytes style its) (values #f #f)))
  (cond
    [(not new) (refuse "This file has no list of styles, so its cells can have no formats. Save it once in Excel to change that.")]
    [(= new style) (values st style)]
    [else
     (define c (state-contents st))
     (define looks (sheet-looks (vector-ref (contents-sheets c) 0)))
     (define with-look
       (if (< new (vector-length looks))
           looks
           (list->vector (append (vector->list looks) (list (look-with (vector-ref looks style) its))))))
     (values (struct-copy state st [parts (hash-set (state-parts st) path now)] [shown #f]
                          [contents (if (eq? looks with-look) c (struct-copy contents c [sheets (vector-map-all (lambda (s) (struct-copy sheet s [looks with-look])) (contents-sheets c))]))])
             new)]))

(define (look-with l its)
  (case (car its)
    [(bold) (struct-copy look l [bold? (cadr its)])]
    [(fill) (struct-copy look l [fill (cadr its)])]
    [(wrap) (struct-copy look l [wrap? (cadr its)])]
    [(align) (struct-copy look l [align (case (cadr its) [(left) 'start] [(right) 'end] [else 'center])])]
    [else (struct-copy look l [format (parse-number-format (cadr its))])]))

(define most-looked 200000)
(define (cells-looked w st i ranges its)
  (when (> (for/sum ([r (in-list ranges)]) (* (add1 (- (third r) (first r))) (add1 (- (fourth r) (second r))))) most-looked) (refuse "These are too many cells to give a look at once."))
  (define s (sheet-of st i))
  (define sx (hash-ref (state-xml st) i))
  (define style-at (styles-in st i))
  (define rows (for/hasheqv ([r (in-vector (sheet-xml-rows sx))]) (values (row-xml-number r) r)))
  (define-values (with _styles cells)
    (for*/fold ([st st] [styles (hasheqv)] [cells '()]) ([range (in-list ranges)] [row (in-inclusive-range (first range) (third range))]
                                                         [written (in-value (let ([r (hash-ref rows row #f)]) (if r (for/hasheqv ([c (in-list (row-cells r))]) (values (cell-xml-column c) c)) (hasheqv))))]
                                                         [column (in-inclusive-range (second range) (fourth range))])
      (define style (style-at row column))
      (define-values (st* new) (if (hash-has-key? styles style) (values st (hash-ref styles style)) (with-style w st style its)))
      (define-values (old bytes) (values (cell-at s row column) (hash-ref written column #f)))
      (define now (cell column (and old (cell-value old)) new (and old (cell-formula old))))
      (values st* (hash-set styles style new)
              (if (and (= style new) bytes) cells (cons (list i row column now (and bytes (cell-xml-with-style bytes new))) cells)))))
  (define done (cells-put w with cells))
  (if (eq? (car its) 'wrap) (heights-freed done i ranges) done))

;; After typing: the rows where a text that goes on in more lines was typed.
(define (rows-fitted st i typed)
  (define s (sheet-of st i))
  (define rows (remove-duplicates (for/list ([t (in-list typed)] #:when (look-wrap? (look-at s (first t) (second t) (cell-at s (first t) (second t))))) (first t))))
  (if (null? rows) st (heights-freed st i (for/list ([r (in-list rows)]) (list r 0 r 0)))))

;; A row's height goes, unless a person has set it, so that every program makes the row as high as its words are now.
(define (heights-freed st i ranges)
  (define (in-them? n) (for/or ([r (in-list ranges)]) (<= (first r) n (third r))))
  (define sx (hash-ref (state-xml st) i))
  (define freed (make-hasheqv))
  (define rows
    (for/vector #:length (vector-length (sheet-xml-rows sx)) ([r (in-vector (sheet-xml-rows sx))])
      (define now (and (in-them? (row-xml-number r)) (row-without-height r)))
      (when now (hash-set! freed (row-xml-number r) #t))
      (or now r)))
  (define s (sheet-of st i))
  (define heights (for/hasheqv ([(r h) (in-hash (sheet-heights s))] #:unless (hash-has-key? freed r)) (values r h)))
  (struct-copy state st [xml (hash-set (state-xml st) i (struct-copy sheet-xml sx [rows rows]))] [contents (with-sheet (state-contents st) i (struct-copy sheet s [heights heights]))] [shown #f]))


;; ---- merged cells -----------------------------------------------------------------------------------

(define (merged-in st i its) (apply merges-in (sheet-merges (sheet-of st i)) its))
(define (every-merge s) (merges-in (sheet-merges s) 0 0 last-row last-column))
(define (with-merges st i gone more)
  (define s (sheet-of st i))
  (define sx (hash-ref (state-xml st) i))
  (define (gone? m) (and (member m gone) #t))
  (struct-copy state st [xml (hash-set (state-xml st) i (struct-copy sheet-xml sx [tail (tail-with-merges (sheet-xml-tail sx) (sheet-xml-prefix sx) gone? more)]))]
               [contents (with-sheet (state-contents st) i (struct-copy sheet s [merges (make-merges (append (if more (list more) '()) (remove* gone (every-merge s))))]
                                                                                   [rows (if more (max (sheet-rows s) (add1 (merge-bottom more))) (sheet-rows s))]
                                                                                   [columns (if more (max (sheet-columns s) (add1 (merge-right more))) (sheet-columns s))]))]
               [shown #f]))
(define (cells-unmerged st i its)
  (define gone (merged-in st i its))
  (when (null? gone) (refuse "There are no merged cells here."))
  (with-merges st i gone #f))
(define (cells-merged st i its)
  ;; merged cells that it cuts are in it as a whole
  (define-values (top left bottom right gone)
    (let grow ([top (first its)] [left (second its)] [bottom (third its)] [right (fourth its)])
      (define found (merged-in st i (list top left bottom right)))
      (define-values (t l b r)
        (values (apply min top (map merge-top found)) (apply min left (map merge-left found)) (apply max bottom (map merge-bottom found)) (apply max right (map merge-right found))))
      (if (equal? (list t l b r) (list top left bottom right)) (values top left bottom right found) (grow t l b r))))
  (when (and (= top bottom) (= left right)) (refuse "Select the cells that are to become one."))
  (for ([t (in-list (contents-tables (state-contents st)))])
    (when (and (= (table-sheet t) i) (<= (table-top t) bottom) (<= top (table-bottom t)) (<= (table-left t) right) (<= left (table-right t))) (refuse "Cells of an Excel table cannot be merged.")))
  (define s (sheet-of st i))
  (for* ([l (in-vector (sheet-lines s))] #:when (<= top (line-row l) bottom) [c (in-vector (line-cells l))] #:when (<= left (cell-column c) right))
    (when (and (or (cell-value c) (cell-formula c)) (not (and (= (line-row l) top) (= (cell-column c) left))))
      (refuse "Merged cells show only what is in the first of them. Empty the others first, or put their texts together with Join Columns.")))
  (with-merges st i gone (merge top left bottom right)))

;; ---- hidden rows and columns ------------------------------------------------------------------------

(define (with-hidden st i rows columns)
  (define c (state-contents st))
  (define hiddens (vector-copy-of (contents-hidden c)))
  (define (in-order all) (list->vector (sort (remove-duplicates all) <)))
  (vector-set! hiddens i (cons (in-order rows) (in-order columns)))
  (struct-copy state st [contents (struct-copy contents c [hidden hiddens])] [shown #f]))
(define (hidden-in st i) (let ([its (vector-ref (contents-hidden (state-contents st)) i)]) (values (vector->list (car its)) (vector->list (cdr its)))))
(define (numbers-in ranges) (append* (for/list ([r (in-list ranges)]) (range (car r) (add1 (cdr r))))))

;; Which rows are hidden changes what SUBTOTAL and AGGREGATE come to.
(define (with-rows w st i change)      ; change: a row's number -> 'hide, 'show or #f
  (define sx (hash-ref (state-xml st) i))
  (define counts? (for/or ([r (in-vector (sheet-xml-rows sx))]) (regexp-match? #rx#"SUBTOTAL|AGGREGATE" (row-xml-bytes r))))
  (define ready (if counts? (unshared st i) st))
  (define now (hash-ref (state-xml ready) i))
  (define rows (for/vector ([r (in-vector (sheet-xml-rows now))]) (case (change (row-xml-number r)) [(hide) (row-with-hidden now r (row-xml-number r) #t)] [(show) (row-with-hidden now r (row-xml-number r) #f)] [else r])))
  (define places
    (if counts?
        (for*/list ([r (in-vector rows)] #:when (regexp-match? #rx#"SUBTOTAL|AGGREGATE" (row-xml-bytes r)) [c (in-list (row-cells r))] #:when (regexp-match? #rx#"SUBTOTAL|AGGREGATE" (cell-xml-bytes c)))
          (list i (row-xml-number r) (cell-xml-column c)))
        '()))
  (values rows places))
(define (rows-hidden w st i ranges) (rows-seen w st i (numbers-in ranges) '()))
(define (rows-seen w st i hide show)
  (define wanted (for/hasheqv ([r (in-list hide)]) (values r #t)))
  (define wanted-back (for/hasheqv ([r (in-list show)]) (values r #t)))
  (define-values (rows places) (with-rows w st i (lambda (r) (cond [(hash-ref wanted r #f) 'hide] [(hash-ref wanted-back r #f) 'show] [else #f]))))
  (define sx (hash-ref (state-xml (if (null? places) st (unshared st i))) i))
  (define there (for/hasheqv ([r (in-vector rows)]) (values (row-xml-number r) #t)))
  (define more (for/list ([r (in-hash-keys wanted)] #:unless (hash-ref there r #f)) (row-with-hidden sx #f r #t)))
  (define all (if (null? more) rows (list->vector (sort (append (vector->list rows) more) < #:key row-xml-number))))
  (define-values (before columns) (hidden-in st i))
  (define now
    (with-hidden (struct-copy state st [xml (hash-set (state-xml st) i (struct-copy sheet-xml sx [rows all]))]) i
      (append (filter (lambda (r) (not (hash-ref wanted-back r #f))) before) hide) columns))
  (if (null? places) now (worked-out w now places)))
(define (with-head-hidden st i columns)
  (define sx (hash-ref (state-xml st) i))
  (define hidden (for/hasheqv ([c (in-list columns)]) (values c #t)))
  (define usual (pixels->width (sheet-width (sheet-of st i))))
  (struct-copy state st [xml (hash-set (state-xml st) i (struct-copy sheet-xml sx [head (columns-hidden (sheet-xml-head sx) (sheet-xml-prefix sx) (lambda (c) (hash-ref hidden c #f)) usual)]))]))
(define (with-columns-hidden st i ranges)
  (define-values (rows before) (hidden-in st i))
  (define columns (append before (numbers-in ranges)))
  (with-hidden (with-head-hidden st i columns) i rows columns))
(define (all-shown w st i)
  (define-values (rows columns) (hidden-in st i))
  (when (and (null? rows) (null? columns)) (refuse "No row or column of this sheet is hidden."))
  (define active (filter filter-active? (filters-of (book-of w st) st i)))
  (define mine (filter (lambda (r) (not (for/or ([f (in-list active)]) (< (file-filter-top f) r (add1 (file-filter-bottom f)))))) rows))
  (when (and (null? mine) (null? columns)) (refuse "The rows that do not show are left out by the filter. Clear Filter shows them."))
  (define with-rows-shown (if (null? mine) st (rows-seen w st i '() mine)))
  (define-values (left _columns) (hidden-in with-rows-shown i))
  (with-hidden (if (null? columns) with-rows-shown (with-head-hidden with-rows-shown i '())) i left '()))

;; ---- what the file allows ---------------------------------------------------------------------------

(define (rules-of st i) (sheet-rules (sheet-of (with-own-filter st i) i)))
;; What one of a rule's formulas comes to at a cell: see asked in calculate.rkt.
(define (asker b st i one r c)
  (define-values (rows columns) (rule-shift one r c))
  (lambda (formula as) (asked-of b (state-contents st) formula as (place i r c rows columns))))
(define most-choices 5000)
(define (listed-in ask one) (if (rule-one one) (ask (rule-one one) 'range) '?))      ; '?, a zone or a list of values
(define (zone-values st z)       ; (list value sheet row column) for what is not empty
  (define s (sheet-of st (zone-sheet z)))
  (for*/list ([l (in-vector (sheet-lines s))] #:when (<= (zone-top z) (line-row l) (zone-bottom z)) [c (in-vector (line-cells l))]
              #:when (and (<= (zone-left z) (cell-column c) (zone-right z)) (cell-value c)))
    (list (cell-value c) s (line-row l) (cell-column c))))
;; seen: the values of the ranges that were asked for already
(define (broken-rule b st i r c rules [seen (make-hash)])
  (define one (rule-at rules r c))
  (define s (sheet-of st i))
  (define v (let ([its (cell-at s r c)]) (and its (cell-value its))))
  (define ask (and one v (rule-style one) (asker b st i one r c)))
  (and ask
       (not (allows? one v (cell-text s r c) (lambda (f) (ask f 'value))
                     (lambda ()
                       (define its (listed-in ask one))
                       (if (zone? its) (hash-ref! seen its (lambda () (map first (zone-values st its)))) its))))
       one))
(define (allowed-only w st i typed)
  (define rules (rules-of st i))
  (define seen (make-hash))
  (unless (null? rules)
    (define b (book-of w st))
    (for ([t (in-list typed)])
      (define one (broken-rule b st i (first t) (second t) rules seen))
      (when (and one (eq? (rule-style one) 'stop))
        (refuse (if (null? (cdr typed)) (answer-of one) (format "~a~a: ~a" (column->letters (second t)) (add1 (first t)) (answer-of one)))))))
  st)
(define (rulebook-of b st i)
  (define rules (rules-of st i))
  (define (list-at r c) (let ([one (rule-at rules r c)]) (and one (rule-picks? one) one)))
  (and (pair? rules)
       (rulebook (lambda (r c) (and (list-at r c) #t))
                 (lambda (r c)
                   (define one (list-at r c))
                   (define its (cond [(not one) '()] [(written-list one) => values] [else (listed-in (asker b st i one r c) one)]))
                   (define its-look (look-of (sheet-of st i) (cell-at (sheet-of st i) r c)))
                   (define (typed-for v shown) (to-type v shown (look-format its-look) (sheet-date1904? (sheet-of st i))))
                   (define all
                     (cond [(eq? its '?) '()]
                           [(zone? its) (for/list ([v (in-list (zone-values st its))]) (let ([shown (cell-text (second v) (third v) (fourth v))]) (list shown (typed-for (first v) shown))))]
                           [(and one (written-list one)) (for/list ([t (in-list its)]) (list t t))]
                           [else (for/list ([v (in-list its)]) (let ([shown (if (string? v) v (format "~a" v))]) (list shown (typed-for v shown))))]))
                   (define different (remove-duplicates (filter (lambda (a) (not (string=? (first a) ""))) all)))
                   (if (> (length different) most-choices) (take different most-choices) different))
                 (lambda (r c) (let ([one (rule-at rules r c)]) (and one (rule-prompt one))))
                 (lambda (r c) (let ([one (broken-rule b st i r c rules)]) (and one (answer-of one)))))))
;; What a person would type to get this value, in a cell with this format.
(define (to-type v shown format date1904?)
  (define (gives? s) (let-values ([(now formula _code) (with-handlers ([exn:fail:user? (lambda (_) (values #f #f #f))]) (typed-value s format #:date1904? date1904?))]) (and (not formula) (equal? now v))))
  (cond [(gives? shown) shown] [(string? v) (string-append "'" v)] [(real? v) (number->string v)] [else (symbol->string v)]))

;; ---- the filter -------------------------------------------------------------------------------------

(define (tables-on st i) (filter (lambda (t) (= (table-sheet t) i)) (contents-tables (state-contents st))))
(define (filters-of b st i) (all-filters b (state-contents (with-own-filter st i)) i))
;; The sheet's own as its bytes have it now, since it goes along with rows and columns there.
(define (with-own-filter st i)
  (define sx (hash-ref (state-xml st) i #f))
  (define f (and sx (read-filter (sheet-xml-tail sx) #f)))
  (if sx (struct-copy state st [contents (with-sheet (state-contents st) i (struct-copy sheet (sheet-of st i) [filters (if f (list f) '())] [rules (read-rules (sheet-xml-tail sx))]))]) st))
(define (filtered-in-file w st i table top left bottom right columns)
  (define b (book-of w st))
  (define all (filters-of b st i))
  (define old (findf (lambda (f) (equal? (file-filter-table f) table)) all))
  (define now (file-filter table top left bottom right (for/hasheqv ([c (in-list columns)]) (values (car c) (cdr c)))))
  (when (and old (pair? columns) (for/or ([(c keys) (in-hash (file-filter-columns old))]) (and (eq? keys 'other) (not (assv c columns)))))
    (refuse "This sheet has a filter from Excel that Rackmac cannot work out. Clear the filter first."))
  (define s (sheet-of st i))
  (define away
    (for*/hasheqv ([f (in-list (cons now (remove old all)))] #:when (filter-active? f) [r (in-list (if (memq 'other (hash-values (file-filter-columns f))) (hidden-rows-in st i f) (filter-hides s f)))])
      (values r #t)))
  (define governed (remove-duplicates (append* (for/list ([f (in-list (if old (list old now) (list now)))]) (range (add1 (file-filter-top f)) (add1 (file-filter-bottom f)))))))
  (define-values (hide show) (partition (lambda (r) (hash-ref away r #f)) governed))
  (define (element prefix old) (filter-with (or old (new-filter prefix)) now))
  ;; first the filter and then the rows, as SUBTOTAL asks whether one is set
  (define with
    (cond
      [table
       (define t (or (findf (lambda (t) (and (= (table-sheet t) i) (string=? (table-name t) table))) (contents-tables (state-contents st))) (refuse "This table is not in the file any more.")))
       (define path (table-path b t))
       (define bs (office-part (book-file-file b) path max-large))
       (define p (cond [(regexp-match #px#"<([^:<> /?!]+:)?table[\\s>]" bs) => (lambda (m) (or (cadr m) #""))] [else #""]))
       (define new
         (if (regexp-match? filter-rx bs)
             (regexp-replace filter-rx bs (lambda (all _name) (element p all)))
             (regexp-replace #px#"<(?:[^:<> /]+:)?table\\s[^>]*>" bs (lambda (tag) (bytes-append tag (element p #f))))))
       (struct-copy state st [parts (put (state-parts st) path new)] [shown #f])]
      [else
       (define sx (hash-ref (state-xml st) i))
       (define tail (sheet-xml-tail sx))
       (define p (sheet-xml-prefix sx))
       (define new (if old (regexp-replace filter-rx tail (lambda (all _name) (element p all))) (tail-with-filter tail p (element p #f))))
       (define path (book-file-path b))
       (define names (with-filter-name (office-part (book-file-file b) path max-large) i (range-name (tab-name (list-ref (book-file-tabs b) i)) top left bottom right)))
       (struct-copy state st [parts (put (state-parts st) path names)] [shown #f] [xml (hash-set (state-xml st) i (struct-copy sheet-xml sx [tail new]))])]))
  (rows-seen w with i hide show))
(define (hidden-rows-in st i f) (let-values ([(rows _columns) (hidden-in st i)]) (filter (lambda (r) (< (file-filter-top f) r (add1 (file-filter-bottom f)))) rows)))
;; Excel finds a sheet's filter by a hidden name for its range, too.
(define (with-filter-name bs i range)
  (define its (byte-pregexp (bytes-append #"(?s:<((?:[^:<> /]+:)?definedName)(?=\\s)(?=[^>]*\\sname=[\"']_xlnm._FilterDatabase[\"'])(?=[^>]*\\slocalSheetId=[\"']" (utf-8 (number->string i)) #"[\"'])([^>]*)>.*?</\\1>)")))
  (define said (utf-8 (escaped range)))
  (define (name p) (bytes-append #"<" p #"definedName name=\"_xlnm._FilterDatabase\" localSheetId=\"" (utf-8 (number->string i)) #"\" hidden=\"1\">" said #"</" p #"definedName>"))
  (cond
    [(regexp-match? its bs) (regexp-replace its bs (lambda (_all tag attributes) (bytes-append #"<" tag attributes #">" said #"</" tag #">")))]
    [(with-last-element bs #"definedNames" name) => values]
    [else
     (define at (cdar (regexp-match-positions #px#"(?s:.*</(?:[^:<> /]+:)?(?:externalReferences|functionGroups|sheets)>)" bs)))
     (define p (or (cadr (regexp-match #px#"<([^:<> /?!]+:)?workbook[\\s>]" bs)) #""))
     (bytes-append (subbytes bs 0 at) #"<" p #"definedNames>" (name p) #"</" p #"definedNames>" (subbytes bs at))]))

;; ---- rows that stay, and comments -------------------------------------------------------------------

(define (rows-frozen st i count)
  (define sx (hash-ref (state-xml st) i))
  (define s (sheet-of st i))
  (define p (sheet-xml-prefix sx))
  (define columns (sheet-frozen-columns s))
  (define pane
    (if (and (zero? count) (zero? columns))
        #""
        (bytes-append #"<" p #"pane" (if (zero? columns) #"" (utf-8 (format " xSplit=\"~a\"" columns))) (if (zero? count) #"" (utf-8 (format " ySplit=\"~a\"" count)))
                      (utf-8 (format " topLeftCell=\"~a~a\" activePane=\"~a\" state=\"frozen\"/>" (column->letters columns) (add1 count) (cond [(zero? columns) "bottomLeft"] [(zero? count) "topRight"] [else "bottomRight"]))))))
  ;; the first view; where somebody looked goes, as rows above it could not be reached any more
  (define (viewed view)
    (define tag (regexp-replace #px#"\\stopLeftCell=(?:\"[^\"]*\"|'[^']*')" (car (regexp-match #rx#"^<[^>]*>" view)) #""))
    (define inside (cond [(regexp-match #px#"(?s:^<[^>]*(?<!/)>(.*)</[^>]*>$)" view) => cadr] [else #""]))
    (define rest (regexp-replace* #px#"(?s:<((?:[^:<> /]+:)?(?:pane|selection))(?:\\s[^>]*)?(?:(?<=/)>|>.*?</\\1>))" inside #""))
    (bytes-append (regexp-replace #rx#"/?>$" tag #">") pane rest #"</" p #"sheetView>"))
  (define head (sheet-xml-head sx))
  (define view #px#"(?s:<((?:[^:<> /]+:)?sheetView)(?:\\s[^>]*)?(?:(?<=/)>|>.*?</\\1>))")
  (define now
    (if (regexp-match? view head)
        (regexp-replace view head (lambda (all _name) (viewed all)))
        (let ([at (caar (regexp-match-positions #px#"<(?:[^:<> /]+:)?(?:sheetFormatPr|cols|sheetData)[\\s/>]" head))])
          (bytes-append (subbytes head 0 at) #"<" p #"sheetViews>" (viewed (bytes-append #"<" p #"sheetView workbookViewId=\"0\"/>")) #"</" p #"sheetViews>" (subbytes head at)))))
  (struct-copy state st [xml (hash-set (state-xml st) i (struct-copy sheet-xml sx [head now]))]
               [contents (with-sheet (state-contents st) i (struct-copy sheet s [frozen-rows count]))] [shown #f]))

;; A cell without a comment gets a note, and one that has some an answer: in its thread, and in the note.
(define (comment-added w st i row column author text when)
  (define b (book-of w st))
  (define file (book-file-file b))
  (define path (tab-path (list-ref (book-file-tabs b) i)))
  (define relations (office-relations file path))
  (define (part name) (office-part file name max-large))
  (define (no-room) (refuse "This file has no room for a comment."))
  (define (named type) (for/first ([r (in-hash-values relations)] #:when (string=? (car r) type)) (cdr r)))
  (define here (filter (lambda (c) (and (= (comment-row c) row) (= (comment-column c) column))) (read-comments file path (book-file-path b))))
  (define notes (named "comments"))
  (define old (and notes (part notes)))
  (define (free pattern) (for/first ([n (in-naturals 1)] #:unless (part (format pattern n))) (format pattern n)))
  (cond
    [(pair? here)
     (define threads (named "threadedComment"))
     (define people (for/first ([r (in-hash-values (book-file-relations b))] #:when (string=? (car r) "person")) (cdr r)))
     (define-values (people-now person) (if (and people (part people)) (people-with (part people) author) (values #f "")))
     (define answered (and threads people-now (part threads) (thread-with (part threads) row column person when text)))
     (define with-note (if old (put (state-parts st) notes (comments-answered old row column (if answered "Reply" author) text)) (state-parts st)))
     (unless (or old answered) (no-room))
     (struct-copy state st [shown #f] [parts (if answered (put (put with-note threads answered) people people-now) with-note)])]
    [else
     (define sx (hash-ref (state-xml st) i))
     (define legacy (let ([m (regexp-match #px#"<(?:[^:<> /]+:)?legacyDrawing\\s[^>]*?:id=[\"']([^\"']*)[\"']" (sheet-xml-tail sx))]) (and m (hash-ref relations (bytes->string/utf-8 (cadr m) #\?) #f))))
     (define boxes-path (or (and legacy (part (cdr legacy)) (cdr legacy)) (free "xl/drawings/vmlDrawing~a.vml")))
     (define notes-path (if old notes (free "xl/comments~a.xml")))
     (define links (links-of path))
     (define-values (links-1 _id) (if old (values (part links) #f) (one-more-link (part links) (link-type "comments") notes-path)))
     (define-values (links-2 id) (if legacy (values links-1 #f) (one-more-link links-1 (link-type "vmlDrawing") boxes-path)))
     (define types (or (part "[Content_Types].xml") (no-room)))
     (define types-1 (if old types (or (typed types notes-path #"spreadsheetml.comments+xml") (no-room))))
     (define types-2 (if legacy types-1 (or (typed types-1 boxes-path #"vmlDrawing") (no-room))))
     (define parts
       (for/fold ([all (state-parts st)])
                 ([p (list (cons notes-path (comments-with (or old empty-comments) row column author text)) (cons boxes-path (boxes-with (or (and legacy (part boxes-path)) empty-boxes) row column i))
                           (cons "[Content_Types].xml" types-2))])
         (put all (car p) (cdr p))))
     (struct-copy state st [shown #f] [parts (if links-2 (put parts links links-2) parts)]
                  [xml (if legacy (state-xml st) (hash-set (state-xml st) i (struct-copy sheet-xml sx [tail (tail-with-boxes (sheet-xml-tail sx) (sheet-xml-prefix sx) id)])))])]))

(define (comment-deleted w st i row column)
  (define b (book-of w st))
  (define file (book-file-file b))
  (struct-copy state st [shown #f]
               [parts (for/fold ([parts (state-parts st)]) ([name (in-list (comment-parts file (tab-path (list-ref (book-file-tabs b) i))))])
                        (define old (office-part file name max-large))
                        (define now (and old (comments-without old row column)))
                        (if (or (not now) (equal? old now)) parts (put parts name now)))]))

;; Excel holds a file for damaged when a table's column is not named as the cell above it says.
(define (headings-typed w st i cells)
  (define tables (tables-on st i))
  (define changes
    (for*/list ([t (in-list tables)] [c (in-list cells)] #:when (and (table-headings? t) (= (first c) (table-top t)) (<= (table-left t) (second c) (table-right t))))
      (list t (- (second c) (table-left t)) (cell-value (third c)))))
  (cond
    [(null? changes) st]
    [else
     (define b (book-of w st))
     (define parts
       (for/fold ([parts (state-parts st)]) ([t (in-list (remove-duplicates (map first changes) eq?))])
         (define its (filter (lambda (c) (eq? (first c) t)) changes))
         (define names (for/list ([name (in-list (table-columns t))] [k (in-naturals)]) (cond [(findf (lambda (c) (= (second c) k)) its) => third] [else name])))
         (unless (andmap string? names) (refuse "The heading of a column in an Excel table must be a text."))
         (when (check-duplicates (map string-foldcase names)) (refuse "Two columns of an Excel table cannot have the same heading."))
         (for ([c (in-list its)])
           (define old (list-ref (table-columns t) (second c)))
           (define (uses? f)
             (and (string-contains? f "[")
                  (for/or ([p (in-list (formula-pieces f))]) (and (piece? p) (eq? (piece-kind p) 'bracket) (string-contains? (string-foldcase (piece-text p)) (string-foldcase old))))))
           (when (or (ormap uses? (hash-values (book-file-names b)))
                     (for*/or ([s (in-vector (contents-sheets (state-contents st)))] [l (in-vector (sheet-lines s))] [c (in-vector (line-cells l))] #:when (cell-formula c))
                       (uses? (formula->string (cell-formula c)))))
             (refuse (format "Formulas use the column ~a by its name. Change its heading in Excel, which changes them too." old))))
         (define path (table-path b t))
         (define left names)
         (hash-set parts path
                   (regexp-replace* #px#"(<(?:[^:<> /]+:)?tableColumn\\s[^>]*?\\bname=)(?:\"[^\"]*\"|'[^']*')" (office-part (book-file-file b) path max-large)
                                    (lambda (_all before)
                                      (begin0 (bytes-append before #"\"" (string->bytes/utf-8 (string-replace (escaped (car left)) "\n" "_x000a_")) #"\"") (set! left (cdr left))))))))
     (with-tables w (struct-copy state st [parts parts]))]))
(define (with-tables w st) (struct-copy state st [contents (struct-copy contents (state-contents st) [tables (read-tables (book-of w st))])]))

(define (cells-copied w st i copies)
  (define s (sheet-of st i))
  (define array? (spreads-in s))
  (define style-at (styles-in st i))
  (define cells
    (for/list ([c (in-list copies)])
      (define-values (row column from-row from-column) (apply values c))
      (when (or (array? row column row column) (array? from-row from-column from-row from-column)) (refuse array-words))
      (define from (cell-at s from-row from-column))
      (list row column (cell column (and from (cell-value from)) (style-at from-row from-column) (and from (cell-formula from) (formula-shifted (formula->string (cell-formula from)) (- row from-row) (- column from-column)))) #f)))
  (with-new-cells w (headings-typed w st i cells) i cells))

(define last-row 1048576)
(define last-column 16384)
(define (rows-ordered w st0 i first-row order left right)
  (define st (unshared st0 i))
  (define s (sheet-of st i))
  (define-values (last-one end) (values (+ first-row (vector-length order) -1) (or right (sub1 last-column))))
  (unless (null? (merges-in (sheet-merges s) first-row left last-one end)) (refuse "These rows have merged cells, so they cannot be sorted."))
  (when ((spreads-in s) first-row left last-one end) (refuse "These rows have an array formula, so they cannot be sorted."))
  (check-headings-stay st i (for/list ([(from k) (in-indexed order)] #:unless (= from (+ first-row k))) from) left end)
  (define sx (hash-ref (state-xml st) i))
  (define rows (for/hasheqv ([r (in-vector (sheet-xml-rows sx))] #:when (<= first-row (row-xml-number r) last-one)) (values (row-xml-number r) (for/hasheqv ([c (in-list (row-cells r))]) (values (cell-xml-column c) c)))))
  (define cells
    (for*/list ([(from k) (in-indexed order)] [to (in-value (+ first-row k))] #:unless (= from to)
                [column (in-list (sort (remove-duplicates (filter (lambda (c) (<= left c end)) (append (hash-keys (hash-ref rows from (hasheqv))) (hash-keys (hash-ref rows to (hasheqv)))))) <))])
      (define old (cell-at s from column))
      (define bytes (hash-ref (hash-ref rows from (hasheqv)) column #f))
      (define (shifted text)
        (define now (formula-shifted text (- to from) 0))
        (define (lost f) (length (regexp-match* #rx"#REF!" f)))
        (when (> (lost now) (lost text))
          (refuse (format "The formula in ~a~a uses rows that it would lose when it is sorted. Select only the rows that are to be sorted, without that one." (column->letters column) (add1 from))))
        now)
      (define c (and old (cell column (cell-value old) (cell-style old) (and (cell-formula old) (shifted (formula->string (cell-formula old)))))))
      (define moved (and bytes (cell-xml-in-row bytes to column)))
      (list to column c (cond [(not moved) #f] [(has-formula? moved) (cell-xml-with-formula moved shifted values)] [else moved]))))
  (define places (for/hasheqv ([(from k) (in-indexed order)]) (values from (+ first-row k))))
  (define (to row column) (if (<= left column end) (hash-ref places row row) row))
  (with-new-cells w (with-traded w st i to) i cells))
;; Which rows trade places, and between which columns. The headings of an Excel table or a filter are not among its rows, nor are a table's totals.
(define (check-headings-stay st i rows left right)
  (define (across? its-left its-right) (and (<= its-left right) (<= left its-right)))
  (for ([t (in-list (tables-on st i))] #:when (across? (table-left t) (table-right t)))
    (define body-end (- (table-bottom t) (if (table-totals? t) 1 0)))
    (define-values (inside outside) (partition (lambda (r) (<= (table-top t) r (table-bottom t))) rows))
    (when (and (table-headings? t) (memv (table-top t) inside)) (refuse "The headings of an Excel table stay above its rows. Select only rows below them, or one cell in the table."))
    (when (for/or ([r (in-list inside)]) (> r body-end)) (refuse "The totals of an Excel table stay below its rows. Select only rows above them, or one cell in the table."))
    (when (and (pair? inside) (pair? outside)) (refuse "Rows of an Excel table cannot be sorted with rows outside it. Select only rows of the table, or one cell in it.")))
  (for ([f (in-list (sheet-filters (sheet-of (with-own-filter st i) i)))] #:when (across? (file-filter-left f) (file-filter-right f)))
    (when (memv (file-filter-top f) rows) (refuse "The headings of a filter stay above its rows. Select only rows below them, or one cell in the table."))))
;; What is said at cells, and their links, go along with them.
(define (with-traded w st i to)
  (define file (book-file-file (book-of w st)))
  (define parts
    (for/fold ([parts (state-parts st)]) ([name (in-list (comment-parts file (tab-path (list-ref (book-file-tabs (book-of w st)) i))))])
      (define old (office-part file name max-large))
      (define now (and old (cells-traded old to)))
      (if (or (not now) (equal? old now)) parts (put parts name now))))
  (define sx (hash-ref (state-xml st) i))
  (struct-copy state st [parts parts] [xml (hash-set (state-xml st) i (struct-copy sheet-xml sx [tail (cells-traded (sheet-xml-tail sx) to)]))] [shown #f]))

;; ---- rows and columns -------------------------------------------------------------------------------

;; Where numbers are after a change: a procedure of a first and a last one, as in moved-parts.rkt; which one stands at a place now, or #f for a new one.
(define (movement change limit)
  (case (car change)
    [(insert-rows insert-columns)
     (define-values (at n) (values (cadr change) (caddr change)))
     (values (lambda (first last)
               (define (now x) (if (>= x at) (+ x n) x))
               (define-values (a b) (values (now first) (now last)))
               (if (>= a limit) #f (cons a (min b (sub1 limit)))))
             (lambda (place) (cond [(< place at) place] [(< place (+ at n)) #f] [else (- place n)])))]
    [(delete-rows delete-columns)
     (define ranges (if (eq? (car change) 'delete-rows) (cadr change) (list (cons (cadr change) (caddr change)))))
     (define (before x) (for/sum ([r (in-list ranges)]) (max 0 (- (min x (add1 (cdr r))) (car r)))))      ; how many of those before x go
     (define (inside x) (findf (lambda (r) (<= (car r) x (cdr r))) ranges))
     (values (lambda (first last)
               (define a (let next ([x first]) (cond [(inside x) => (lambda (r) (next (add1 (cdr r))))] [else x])))
               (define b (let next ([x last]) (cond [(inside x) => (lambda (r) (next (sub1 (car r))))] [else x])))
               (and (<= a b) (cons (- a (before a)) (- b (before b)))))
             (lambda (place) (let next ([old place] [ranges ranges]) (if (and (pair? ranges) (>= old (caar ranges))) (next (+ old (add1 (- (cdar ranges) (caar ranges)))) (cdr ranges)) old))))]
    [else
     (define-values (first-one last-one before) (apply values (cdr change)))
     (define-values (low high) (values (min first-one before) (max last-one (sub1 before))))
     (define order (columns-moved (add1 high) first-one last-one before))
     (define places (for/hasheqv ([old (in-vector order)] [now (in-naturals)]) (values old now)))
     (values (lambda (first last)
               (cond
                 [(or (< last low) (> first high) (and (<= first low) (>= last high))) (cons first last)]
                 [else
                  (define now (for/list ([x (in-inclusive-range first last)]) (hash-ref places x x)))
                  (define-values (a b) (values (apply min now) (apply max now)))
                  (unless (= (- b a) (- last first)) (refuse "These columns cannot be moved there: merged cells or a formula reach over some of them."))
                  (cons a b)]))
             (lambda (place) (if (<= place high) (vector-ref order place) place)))]))

(define (moved-about w st0 i change)
  (define st (unshared st0 i))
  (define kind (car change))
  (define axis (if (memq kind '(insert-rows delete-rows)) 'row 'column))
  (define limit (if (eq? axis 'row) last-row last-column))
  (define-values (moved which) (movement change limit))
  (define b (book-of w st))
  (define file (book-file-file b))
  (define its (list-ref (book-file-tabs b) i))
  (define s (sheet-of st i))
  (define its-relations (office-relations file (tab-path its)))
  (define (parts-of type) (for/list ([r (in-hash-values its-relations)] #:when (string=? (car r) type)) (cdr r)))
  (check-movable s change axis limit its-relations (tables-on st i) moved)

  ;; formulas on every sheet, and which of them may give something else now
  (define changed-names
    (for/list ([(k text) (in-hash (book-file-names b))] #:unless (string=? text (formula-after text (tab-name its) #f axis moved))) (car k)))
  (define deletes? (memq kind '(delete-rows delete-columns)))
  (define (formula-now text own?)
    (define resized? #f)
    (define (moved* first last)
      (define now (moved first last))
      (unless (and now (= (- (cdr now) (car now)) (- last first))) (set! resized? #t))
      now)
    (define now (formula-after text (tab-name its) own? axis moved*))
    (define (other-ways?)
      (define uses (formula-uses (read-formula text)))
      (or (regexp-match? #px"(?i:\\b(?:rows?|columns?|cell|subtotal)\\()" text)
          (for/or ([u (in-list uses)])
            (cond [(pair? u) #t] [(string? u) (member (string-foldcase u) changed-names)]
                  [else (and deletes? (not ((if (eq? axis 'row) corner-row corner-column) (reference-first u))))]))))
    (values now (or resized? (and (other-ways?) #t))))
  (define-values (formulas dirty)       ; (list sheet row column new-text), at the places of before; the places to work out, at those of now
    (for*/fold ([formulas '()] [dirty '()]) ([(s k) (in-indexed (contents-sheets (state-contents st)))] [l (in-vector (sheet-lines s))] [c (in-vector (line-cells l))]
                                             #:when (and (cell-formula c) (not (spread? (cell-formula c)))))
      (define text (formula->string (cell-formula c)))
      (define-values (now again?) (formula-now text (= k i)))
      (define-values (row column) (values (line-row l) (cell-column c)))
      (define place (if (= k i) (let ([m (if (eq? axis 'row) (moved row row) (moved column column))]) (and m (if (eq? axis 'row) (list k (car m) column) (list k row (car m))))) (list k row column)))
      (values (if (string=? text now) formulas (cons (list k row column now) formulas)) (if (and again? place) (cons place dirty) dirty))))

  ;; the other sheets
  (define with-rules
    (for/fold ([st st]) ([(t k) (in-indexed (book-file-tabs b))] #:when (and (not (= k i)) (tab-path t) (eq? (tab-kind t) 'sheet)))
      (define (now bs) (others-moved bs axis moved (tab-name its)))
      (define tail
        (cond [(hash-ref (state-xml st) k #f) => sheet-xml-tail]
              [else (define bs (office-part file (tab-path t) max-large))
                    (define end (and bs (regexp-match-positions #px#"</(?:[^:<> /]+:)?sheetData>" bs)))
                    (if end (subbytes bs (cdar end)) #"")]))
      (cond [(equal? (now tail) tail) st]
            [else (define ready (with-xml w st k))
                  (define sx (hash-ref (state-xml ready) k))
                  (struct-copy state ready [xml (hash-set (state-xml ready) k (struct-copy sheet-xml sx [tail (now (sheet-xml-tail sx))]))])])))
  (define with-others
    (for/fold ([st with-rules]) ([k (in-list (remove-duplicates (filter (lambda (k) (not (= k i))) (map first formulas))))])
      (define ready (unshared (with-xml w st k) k))
      (define rows (for/hasheqv ([r (in-vector (sheet-xml-rows (hash-ref (state-xml ready) k)))]) (values (row-xml-number r) r)))
      (cells-put w ready
                 (for/list ([f (in-list formulas)] #:when (= (first f) k))
                   (define-values (row column text) (apply values (cdr f)))
                   (define old (cell-at (sheet-of st k) row column))
                   (define bytes (findf (lambda (c) (= (cell-xml-column c) column)) (row-cells (hash-ref rows row))))
                   (list k row column (cell column (cell-value old) (cell-style old) text) (cell-xml-with-formula bytes (lambda (_) text) values))))))

  ;; the sheet itself
  (define sx (hash-ref (state-xml with-others) i))
  (define (own-formula text) (let-values ([(now _again?) (formula-now text #t)]) now))
  (define (own-range r) (or (range-after r axis moved) r))
  (define (with-own c) (if (has-formula? c) (cell-xml-with-formula c own-formula own-range) c))
  (define prefix (sheet-xml-prefix sx))
  (define (styled row cells-of-before)        ; empty cells that look like others
    (for*/list ([p (in-list cells-of-before)] [c (in-value (cell->xml prefix row (cell (car p) #f (cdr p) #f)))] #:when c) c))
  (define rows
    (cond
      [(eq? axis 'row)
       (define kept-rows
         (for*/list ([r (in-vector (sheet-xml-rows sx))] [m (in-value (moved (row-xml-number r) (row-xml-number r)))] #:when m)
           (if (and (= (car m) (row-xml-number r)) (not (has-formula? r))) r (row-with sx r (car m) (lambda (cells) (map with-own cells))))))
       (cond
         [(and (eq? kind 'insert-rows) (positive? (cadr change)))
          (define at (cadr change))
          (define above-it (for/first ([r (in-vector (sheet-xml-rows sx))] #:when (= (row-xml-number r) (sub1 at))) r))
          (define looks (if above-it (for/list ([c (in-list (row-cells above-it))]) (cons (cell-xml-column c) (cell-xml-style c))) '()))
          (define new (filter (lambda (r) (not (row-empty? r))) (for/list ([n (in-range at (+ at (caddr change)))]) (row-with sx #f n (lambda (_) (styled n looks))))))
          (define-values (above below) (partition (lambda (r) (< (row-xml-number r) at)) kept-rows))
          (append above new below)]
         [else kept-rows])]
      [else
       (for/list ([r (in-vector (sheet-xml-rows sx))])
         (row-with sx r (row-xml-number r)
                   (lambda (cells)
                     (define row (row-xml-number r))
                     (define now (for*/list ([c (in-list cells)] [m (in-value (moved (cell-xml-column c) (cell-xml-column c)))] #:when m) (cell-xml-in-row (with-own c) row (car m))))
                     (define new
                       (if (and (eq? kind 'insert-columns) (positive? (cadr change)))
                           (let ([left (findf (lambda (c) (= (cell-xml-column c) (sub1 (cadr change)))) cells)]) (if left (styled row (for/list ([c (in-range (cadr change) (+ (cadr change) (caddr change)))]) (cons c (cell-xml-style left)))) '()))
                           '()))
                     (sort (append now new) < #:key cell-xml-column))))]))
  (define (around bs) (let ([now (around-moved bs axis moved (tab-name its))]) (if (eq? axis 'column) (columns-rearranged now (lambda (place) (or (which place) (and (positive? (cadr change)) (sub1 (cadr change)))))) now)))
  (define moved-sheet (struct-copy sheet-xml sx [head (around (sheet-xml-head sx))] [rows (list->vector rows)] [tail (around (sheet-xml-tail sx))]))

  ;; the other parts that name cells
  (define (with-part parts name change)
    (define old (hash-ref parts name (lambda () (office-part file name max-large))))
    (define now (and old (change old)))
    (if (or (not old) (equal? old now)) parts (put parts name now)))
  (define (change-all parts names change) (for/fold ([parts parts]) ([name (in-list names)]) (with-part parts name change)))
  (define every (map part-key (office-part-names file)))
  (define (like rx) (filter (lambda (n) (regexp-match? rx n)) every))
  (define parts
    (let* ([parts (change-all (state-parts with-others) (append (parts-of "comments") (parts-of "threadedComment")) (lambda (bs) (ranges-moved bs axis moved)))]
           [own-tables (map part-key (parts-of "table"))]
           [parts (for/fold ([parts parts]) ([name (in-list (like #rx"/tables/[^/]*[.]xml$"))])
                    (with-part parts name (lambda (bs) (table-moved bs (tab-name its) (and (member name own-tables) #t) axis moved))))]
           [parts (change-all parts (parts-of "drawing") (lambda (bs) (anchors-moved bs axis moved)))]
           [parts (change-all parts (parts-of "vmlDrawing") (lambda (bs) (notes-moved bs axis moved)))]
           [parts (change-all parts (append (list (book-file-path b)) (like #rx"/charts/chart[^/]*[.]xml$") (like #rx"/charts/chartex[^/]*[.]xml$")) (lambda (bs) (formulas-moved bs (tab-name its) #f axis moved)))])
      (change-all parts (like #rx"pivotcachedefinition[^/]*[.]xml$") (lambda (bs) (pivot-source-moved bs (tab-name its) axis moved)))))
  (define with-parts (struct-copy state with-others [parts parts] [xml (hash-set (state-xml with-others) i moved-sheet)] [shown #f]))
  (define now (open-book (workbook-file w) (hash-set parts (tab-path its) (sheet-xml->bytes moved-sheet))))
  (define-values (again hidden _count) (read-tab now its 2000000))
  (define c (state-contents with-parts))
  (define hiddens (vector-copy-of (contents-hidden c)))
  (vector-set! hiddens i hidden)
  (worked-out w
              (struct-copy state with-parts [contents (struct-copy contents (with-sheet c i again) [hidden hiddens] [tables (read-tables now)])])
              dirty))

(define (check-movable s change axis limit relations tables moved)
  (define kind (car change))
  (define rows? (eq? axis 'row))
  (when (for/or ([r (in-hash-values relations)]) (string=? (car r) "pivotTable"))
    (refuse "This sheet has a pivot table, so its rows and columns can only be added, deleted or moved in Excel."))
  (when (and (memq kind '(insert-rows insert-columns)) (> (+ (max (cadr change) (if rows? (sheet-rows s) (sheet-columns s))) (caddr change)) limit))
    (refuse "The sheet has no room for more."))
  (for* ([l (in-vector (sheet-lines s))] [c (in-vector (line-cells l))] #:when (spread? (cell-formula c)))
    (define range (spread-range (cell-formula c)))
    (define m (regexp-match #rx"^([^:]+):?(.*)$" range))
    (define a (and m (parse-place (cadr m))))
    (define z (or (and m (parse-place (caddr m))) a))
    (define get (if rows? car cdr))
    (define now (and a (moved (get a) (get z))))
    (unless (and now (= (- (cdr now) (car now)) (- (get z) (get a)))) (refuse "An array formula reaches over these cells. It can only be changed in Excel.")))
  (for ([t (in-list tables)])
    (cond
      [rows?
       (define body-end (- (table-bottom t) (if (table-totals? t) 1 0)))
       (when (and (eq? kind 'delete-rows)
                  (let ([gone? (lambda (r) (not (moved r r)))])
                    (and (moved (table-top t) (table-bottom t))
                         (or (and (table-headings? t) (gone? (table-top t))) (and (table-totals? t) (gone? (table-bottom t))) (not (moved (table-first-row t) (max body-end (table-first-row t))))))))
         (refuse "The headings and the last row of an Excel table can only be deleted in Excel."))
       (when (and (eq? kind 'delete-rows) (not (moved (table-top t) (table-bottom t)))) (refuse "An Excel table can only be deleted as a whole in Excel."))]
      [else
       (define now (moved (table-left t) (table-right t)))
       (define same?
         (and now (= (- (cdr now) (car now)) (- (table-right t) (table-left t)))
              (or (not (eq? kind 'move-columns)) (for/and ([c (in-inclusive-range (table-left t) (table-right t))]) (= (- (car (moved c c)) c) (- (car now) (table-left t)))))))
       (unless same? (refuse "The columns of an Excel table can only be added, deleted or moved in Excel."))])))

;; ---- a new sheet ------------------------------------------------------------------------------------

(define (sheet-added w st name)
  (define b (book-of w st))
  (define file (book-file-file b))
  (check-sheet-name name (map tab-name (book-file-tabs b)))
  (define path (book-file-path b))
  (define-values (folder short) (let ([m (regexp-match #rx"^(.*/)?([^/]*)$" path)]) (values (or (cadr m) "") (caddr m))))
  (define links (string-append folder "_rels/" short ".rels"))
  (define taken (map string-foldcase (office-part-names file)))
  (define short-path (for/first ([n (in-naturals 1)] #:unless (member (string-foldcase (format "~aworksheets/sheet~a.xml" folder n)) taken)) (format "worksheets/sheet~a.xml" n)))
  (define (part-of name) (or (office-part file name max-large) (refuse "This file has no room for another sheet.")))
  (define-values (book-bytes link-bytes type-bytes) (values (part-of path) (part-of links) (part-of "[Content_Types].xml")))
  (define (found rx bs) (let ([m (regexp-match rx bs)]) (or (and m (cadr m)) (refuse "This file has no room for another sheet."))))
  (define (before-end bs name element) (or (with-last-element bs name element) (refuse "This file has no room for another sheet.")))
  (define id (for/first ([n (in-naturals 1)] #:unless (hash-has-key? (book-file-relations b) (format "rId~a" n))) (string->bytes/latin-1 (format "rId~a" n))))
  (define number (add1 (apply max 0 (map (lambda (n) (string->number (bytes->string/latin-1 n))) (regexp-match* #px#"\\ssheetId=[\"']([0-9]+)[\"']" book-bytes #:match-select cadr)))))
  ;; the words of the edition of the standard that the file is written in
  (define space (found #px#"xmlns(?::[^=\\s]+)?=[\"']([^\"']*/spreadsheetml/(?:2006/)?main)[\"']" book-bytes))
  (define type (found #px#"Type=[\"']([^\"']*/worksheet)[\"']" link-bytes))
  (define id-name (found #px#"<(?:[^:<> /]+:)?sheet\\s[^>]*?([^\\s:=]+:id)=" book-bytes))
  (define parts
    (hash-set* (state-parts st)
               path (before-end book-bytes #"sheets" (lambda (p) (bytes-append #"<" p #"sheet name=\"" (utf-8 (escaped name)) #"\" sheetId=\"" (utf-8 (number->string number)) #"\" " id-name #"=\"" id #"\"/>")))
               links (before-end link-bytes #"Relationships" (lambda (p) (bytes-append #"<" p #"Relationship Id=\"" id #"\" Type=\"" type #"\" Target=\"" (utf-8 short-path) #"\"/>")))
               "[Content_Types].xml"
               (before-end type-bytes #"Types" (lambda (p) (bytes-append #"<" p #"Override PartName=\"/" (utf-8 (string-append folder short-path)) #"\" ContentType=\"application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml\"/>")))
               (string-append folder short-path)
               (bytes-append #"<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>\n<worksheet xmlns=\"" space #"\"><sheetData/></worksheet>")))
  (define now (open-book (workbook-file w) parts))
  (define-values (s hidden _count) (read-tab now (last (book-file-tabs now)) 1))
  (define c (state-contents st))
  (define (with-last v x) (list->vector (append (vector->list v) (list x))))
  (struct-copy state st [parts parts] [contents (struct-copy contents c [sheets (with-last (contents-sheets c) s)] [hidden (with-last (contents-hidden c) hidden)])] [shown #f]))

(define (check-sheet-name name others)
  (when (string=? (string-trim name) "") (refuse "A sheet needs a name."))
  (when (or (> (string-length name) 31) (regexp-match? #px"[][:*?/\\\\]|^'|'$|[\u0001-\u001F]" name)) (refuse "A sheet's name has at most 31 characters, and none of [ ] : * ? / \\."))
  (when (for/or ([other (in-list others)]) (string-ci=? other name)) (refuse (format "There is already a sheet named ~a." name))))
(define (check-sheets w st)
  (define b (book-of w st))
  (unless (contents-whole? (state-contents st)) (refuse "This file has more cells than Rackmac can change."))
  (when (and (follows-protection?) (locked-sheets? (book-file-file b) (book-file-path b)))
    (refuse "The sheets of this file are protected. Turn the protection off in Excel to change them.")))
(define (locked-sheets? f path) (let ([e (first-named (office-tree f path) "workbookProtection")]) (and e (member (x-attr e 'lockStructure "0") '("1" "true")) #t)))

;; A sheet's name stands in many parts, and with a sheet others go. So these change the parts' bytes, and the file is read again.
(define (read-again w parts)
  (define b (open-book (workbook-file w) parts))
  (state parts (read-contents b) (hasheqv) #f))
(define (tab-place b name) (or (index-where (book-file-tabs b) (lambda (t) (and (tab-shown? t) (string=? (tab-name t) name)))) (refuse "This sheet is not in the file.")))
(define (names-sheets? name) (regexp-match? #rx"[.]xml$" (part-key name)))

(define (sheet-named-again w st old new)
  (check-sheets w st)
  (define parts (parts-with-sheets w st))
  (define b (open-book (workbook-file w) parts))
  (define n (tab-place b old))
  (check-sheet-name new (for/list ([t (in-list (book-file-tabs b))] [i (in-naturals)] #:unless (= i n)) (tab-name t)))
  (define renamed
    (for/fold ([all parts]) ([name (in-list (office-part-names (book-file-file b)))] #:when (names-sheets? name))
      (define bs (office-part (book-file-file b) name max-large))
      (define now (and bs (sheet-renamed bs old new)))
      (if (or (not now) (equal? now bs)) all (put all name now))))
  (define book-bytes (office-part (book-file-file (open-book (workbook-file w) renamed)) (book-file-path b) max-large))
  (define (with-name element) (regexp-replace #px#"(\\sname=)(?:\"[^\"]*\"|'[^']*')" element (lambda (_all before) (bytes-append before #"\"" (utf-8 (escaped new)) #"\""))))
  (read-again w (put renamed (book-file-path b) (with-tab book-bytes n with-name))))

;; Next to the one that it is a copy of.
(define (sheet-copied w st name new)
  (check-sheets w st)
  (define parts (parts-with-sheets w st))
  (define b (open-book (workbook-file w) parts))
  (check-sheet-name new (map tab-name (book-file-tabs b)))
  (define with-copy (parts-with-copy (workbook-file w) parts (tab-place b name) new))
  (when (string? with-copy) (refuse with-copy))
  (read-again w with-copy))

;; Its place among the others: names that are one sheet's alone, and the sheet that shows first, count the sheets.
(define (sheet-moved w st name by)
  (check-sheets w st)
  (define parts (parts-with-sheets w st))
  (define b (open-book (workbook-file w) parts))
  (define tabs (book-file-tabs b))
  (define n (tab-place b name))
  (define to (let next ([i (+ n by)]) (cond [(not (< -1 i (length tabs))) (refuse (if (= by 1) "This sheet is the last one already." "This sheet is the first one already."))] [(tab-shown? (list-ref tabs i)) i] [else (next (+ i by))])))
  (define others (remove n (range (length tabs))))
  (define order (append (take others to) (list n) (drop others to)))      ; which stands at each place now
  (define path (book-file-path b))
  (define old (office-part (book-file-file b) path max-large))
  (define elements (list->vector (regexp-match* sheet-tag old)))
  (define moved (for/fold ([bs old]) ([from (in-list order)] [i (in-naturals)]) (with-tab bs i (lambda (_) (vector-ref elements from)))))
  (define (place-now all) (let ([k (string->number (bytes->string/latin-1 all))]) (utf-8 (number->string (or (index-of order k) k)))))
  (define counted (regexp-replace* #px#"(\\s(?:localSheetId|activeTab)=[\"'])([0-9]+)" moved (lambda (_all before number) (bytes-append before (place-now number)))))
  (read-again w (put parts path (regexp-replace* #px#"\\sfirstSheet=(?:\"[^\"]*\"|'[^']*')" counted #""))))

(define (sheet-deleted w st name)
  (check-sheets w st)
  (define parts (parts-with-sheets w st))
  (define b (open-book (workbook-file w) parts))
  (define n (tab-place b name))
  (define path (book-file-path b))
  (define its (list-ref (book-file-tabs b) n))
  (define left (append (take (book-file-tabs b) n) (drop (book-file-tabs b) (add1 n))))
  (unless (ormap tab-shown? left) (refuse "A file needs one sheet that shows, so the last one cannot be deleted."))
  (define old (office-part (book-file-file b) path max-large))
  ;; names that are the sheet's alone, such as what is printed of it, go with it; those of later sheets count one less
  (define (local-number all) (string->number (bytes->string/latin-1 all)))
  (define names-now
    (regexp-replace* #px#"(?s:<((?:[^:<> /]+:)?definedName)(\\s[^>]*?\\blocalSheetId=[\"'])([0-9]+)([^>]*>)(.*?)</\\1>)" (with-tab old n (lambda (_) #""))
                     (lambda (all tag before number after text)
                       (define k (local-number number))
                       (cond [(= k n) #""] [(> k n) (bytes-append #"<" tag before (utf-8 (number->string (sub1 k))) after text #"</" tag #">")] [else all]))))
  (define first-shown (utf-8 (number->string (index-where left tab-shown?))))
  (define book-now
    (regexp-replace* #px#"(\\s(?:activeTab|firstSheet)=)(?:\"[^\"]*\"|'[^']*')" (regexp-replace #px#"<((?:[^:<> /]+:)?definedNames)>\\s*</\\1>" names-now #"")
                     (lambda (_all before) (bytes-append before #"\"" first-shown #"\""))))
  (define id (for/first ([(id r) (in-hash (book-file-relations b))] #:when (equal? (cdr r) (tab-path its))) id))
  (define links (links-of path))
  (define without (swept (workbook-file w) parts (put (put parts path book-now) links (without-link (office-part (book-file-file b) links max-large) id))))
  (define now (open-book (workbook-file w) without))
  (for ([part (in-list (office-part-names (book-file-file now)))] #:when (names-sheets? part))
    (define bs (office-part (book-file-file now) part max-large))
    (unless (or (not bs) (equal? bs (sheet-renamed bs name "#"))) (refuse (format "Formulas, names or charts elsewhere in the file use the sheet ~a. Change them first, then delete it." name))))
  (read-again w without))

;; ---- charts -----------------------------------------------------------------------------------------

(define utf-8 string->bytes/utf-8)
(define (no-room) (refuse "This sheet has no room for a chart."))
(define (chart-added w st i kind heading rows words columns)
  (define b (book-of w st))
  (define file (book-file-file b))
  (define its (list-ref (book-file-tabs b) i))
  (define s (sheet-of st i))
  (define (part name) (office-part file name max-large))
  (define taken (for/hash ([n (in-list (office-part-names file))]) (values (part-key n) #t)))
  (define (free pattern) (for/first ([n (in-naturals 1)] #:unless (hash-ref taken (format pattern n) #f)) (format pattern n)))
  ;; the other edition of the standard has other names for all of this
  (unless (regexp-match? #rx#"schemas[.]openxmlformats[.]org/spreadsheetml/" (sheet-xml-head (hash-ref (state-xml st) i))) (no-room))

  (define (value r c) (let* ([found (cell-at s r c)] [v (and found (cell-value found))]) (if (or (real? v) (string? v)) v #f)))
  (define every-row (range (car rows) (add1 (cdr rows))))
  (define (range-of from c to) (range-name (tab-name its) from c to c))
  (define (numbers-of c) (source (range-of (car rows) c (cdr rows)) (for/list ([r (in-list every-row)]) (value r c)) "General"))
  (define (words-of c)
    (define all (for/list ([r (in-list every-row)]) (value r c)))
    (define day? (for/or ([r (in-list every-row)] [v (in-list all)]) (and (real? v) (date-format? (look-format (look-of s (cell-at s r c)))))))
    (define code (and (andmap (lambda (v) (or (not v) (real? v))) all) (if day? "yyyy\\-mm\\-dd" "General")))
    (source (range-of (car rows) c (cdr rows)) (if code all (for/list ([r (in-list every-row)]) (cell-text s r c))) code))
  (define chart
    (chart-part kind (and words (words-of words))
                (for/list ([c (in-list columns)]) (cons (and heading (value heading c) (source (range-of heading c heading) (list (cell-text s heading c)) #f)) (numbers-of c)))))

  (define chart-path (free "xl/charts/chart~a.xml"))
  (define old-drawing (for/first ([r (in-hash-values (office-relations file (tab-path its)))] #:when (string=? (car r) "drawing")) (cdr r)))
  (define drawing-path (or old-drawing (free "xl/drawings/drawing~a.xml")))
  (define drawing (if old-drawing (or (part old-drawing) (no-room)) empty-drawing))
  (define-values (drawing-links chart-id) (one-more-link (and old-drawing (part (links-of drawing-path))) (link-type "chart") chart-path))
  ;; at the right of the cells, below what is there already
  (define placed (or (drawing-with-chart drawing chart-id (max (drawing-end drawing) (or heading (car rows))) (add1 (sheet-columns s))) (no-room)))
  (define types (or (typed (or (part "[Content_Types].xml") (no-room)) chart-path #"drawingml.chart+xml") (no-room)))
  (define with-chart (put (put (put (state-parts st) chart-path chart) drawing-path placed) (links-of drawing-path) drawing-links))
  (cond
    [old-drawing (struct-copy state st [parts (put with-chart "[Content_Types].xml" types)] [shown #f])]
    [else
     (define links (links-of (tab-path its)))
     (define-values (sheet-links drawing-id) (one-more-link (part links) (link-type "drawing") drawing-path))
     (define sx (hash-ref (state-xml st) i))
     (struct-copy state st
                  [parts (put (put with-chart "[Content_Types].xml" (or (typed types drawing-path #"drawing+xml") (no-room))) links sheet-links)]
                  [xml (hash-set (state-xml st) i (struct-copy sheet-xml sx [tail (tail-with-drawing (sheet-xml-tail sx) (sheet-xml-prefix sx) drawing-id)]))]
                  [shown #f])]))

(define (chart-deleted w st i id)
  (define b (book-of w st))
  (define path (for/first ([r (in-hash-values (office-relations (book-file-file b) (tab-path (list-ref (book-file-tabs b) i))))] #:when (string=? (car r) "drawing")) (cdr r)))
  (define bs (and path (office-part (book-file-file b) path max-large)))
  (define without (or (and bs (drawing-without bs id)) (refuse "This chart is not in the file.")))
  ;; the relationships that only the chart had
  (define links (or (office-part (book-file-file b) (links-of path) max-large) #""))
  (define (names? bs id) (regexp-match? (byte-regexp (bytes-append #"=[\"']" (utf-8 (regexp-quote id)) #"[\"']")) bs))
  (define links-now
    (for/fold ([links links]) ([id (in-hash-keys (office-relations (book-file-file b) path))] #:when (and (names? bs id) (not (names? without id)))) (without-link links id)))
  (define parts (state-parts st))
  (struct-copy state st [parts (swept (workbook-file w) parts (put (put parts path without) (links-of path) links-now))] [shown #f]))

;; ---- the file ---------------------------------------------------------------------------------------

(define (workbook-bytes w)
  (cond
    [(null? (workbook-steps w)) (workbook-file w)]
    [else
     (define st (state-of w))
     (define b (book-of w st))
     (define with-sheets (parts-with-sheets w st))
     (define cleaned (without-leftovers (workbook-file w) with-sheets (values-in (vector->list (contents-sheets (state-contents st))))))
     (define p (read-package (workbook-file w) #:read-before? #t))
     (define book-path (book-file-path b))
     (define changed (for/fold ([p p]) ([(name bytes) (in-hash cleaned)]) (if bytes (package-set p name bytes) (package-without p name))))
     (define calculated (if (kept-values-count? b (state-contents st)) changed (package-set changed book-path (calculated-on-opening (package-ref changed book-path)))))
     (package->bytes (package-without-signature (without-chain calculated (for/first ([r (in-hash-values (book-file-relations b))] #:when (string=? (car r) "calcChain")) (cdr r)) book-path)))]))
(define (workbook-sheets-locked? w) (let ([b (open-book (workbook-file w))]) (locked-sheets? (book-file-file b) (book-file-path b))))
(define (workbook-asks w)
  (define b (open-book (workbook-file w)))
  (define sharing (first-named (office-tree (book-file-file b) (book-file-path b)) "fileSharing"))
  (append (if (office-file-final? (book-file-file b)) (list marked-final) '())
          (if (and sharing (member (x-attr sharing 'readOnlyRecommended "0") '("1" "true"))) (list asks-for-reading) '())
          (if (and sharing (or (x-attr sharing 'hashValue) (x-attr sharing 'reservationPassword))) (list has-password) '())))
(define (workbook-signed? w) (and (null? (workbook-steps w)) (office-file-signed? (book-file-file (open-book (workbook-file w))))))

;; The parts that are changed, those of the sheets too.
(define (parts-with-sheets w st)
  (define tabs (book-file-tabs (book-of w st)))
  (for/fold ([parts (state-parts st)]) ([(i sx) (in-hash (state-xml st))])
    (put parts (tab-path (list-ref tabs i)) (sheet-xml->bytes (with-dimension sx (sheet-of st i))))))

(define (with-dimension sx s)
  (define last-cell (string-append (column->letters (max 0 (sub1 (sheet-columns s)))) (number->string (max 1 (sheet-rows s)))))
  (struct-copy sheet-xml sx [head (regexp-replace #px#"(<(?:[^:<> /]+:)?dimension\\s[^>]*?\\bref=)\"[^\"]*\"" (sheet-xml-head sx)
                                                  (lambda (_all before) (bytes-append before #"\"A1:" (string->bytes/latin-1 last-cell) #"\"")))]))

;; Whether a program that opens the file had better not work it out: the workbook reads another one, which that program may not have, and every value is known.
(define (kept-values-count? b c)
  (and (for/or ([r (in-hash-values (book-file-relations b))]) (string=? (car r) "externalLink"))
       (contents-whole? c)
       (not (for*/or ([s (in-vector (contents-sheets c))] [l (in-vector (sheet-lines s))] [cell (in-vector (line-cells l))]) (eq? (cell-value cell) '?)))))
;; Excel works everything out when it opens the file, so that what is not known here is right there.
(define (calculated-on-opening bs)
  (define has #px#"<((?:[^:<> /]+:)?)calcPr(?=[\\s/>])([^>]*?)(/?)>")
  (cond
    [(regexp-match? has bs)
     (regexp-replace has bs (lambda (_all prefix attributes close)
                              (bytes-append #"<" prefix #"calcPr" (regexp-replace* #px#"\\sfullCalcOnLoad=(?:\"[^\"]*\"|'[^']*')" attributes #"") #" fullCalcOnLoad=\"1\"" close #">")))]
    [else       ; where the order of a workbook's elements wants it
     (define at (cdar (or (regexp-match-positions #px#"(?s:.*</(?:[^:<> /]+:)?(?:definedNames|externalReferences|functionGroups|sheets)>)" bs) '((0 . 0)))))
     (define prefix (or (cadr (regexp-match #px#"<((?:[^:<> /?!]+:)?)workbook[\\s>]" bs)) #""))
     (bytes-append (subbytes bs 0 at) #"<" prefix #"calcPr fullCalcOnLoad=\"1\"/>" (subbytes bs at))]))

;; Without the order in which Excel worked the formulas out, which it makes again: an old one names cells that have none.
(define (without-chain p chain book-path)
  (define-values (folder file) (let ([m (regexp-match #rx"^(.*/)?([^/]*)$" book-path)]) (values (or (cadr m) "") (caddr m))))
  (define (without p name rx) (let ([bs (package-ref p name)]) (if bs (package-set p name (regexp-replace* rx bs #"")) p)))
  (if chain
      (let* ([p (pkg (filter (lambda (part) (not (string-ci=? (part-name part) chain))) (pkg-parts p)))]
             [p (without p (string-append folder "_rels/" file ".rels") #px#"<(?:[^:<> /]+:)?Relationship\\s[^>]*/calcChain\"[^>]*(?:(?<=/)>|>\\s*</[^>]*>)")])
        (without p "[Content_Types].xml" #px#"<(?:[^:<> /]+:)?Override\\s[^>]*calcChain[.]xml\"[^>]*(?:(?<=/)>|>\\s*</[^>]*>)"))
      p))
