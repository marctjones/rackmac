#lang racket/base
;; .xls files, of Excel 97 to 2003 ([MS-XLS]) as the sheets of rackmac-sheets. A file is one run of records: first those of the whole workbook, with its texts and
;; looks, then those of each sheet. A formula shows what the program that wrote the file had for it; only those that ask for the day or the time are worked
;; out again.
;;
;; Every number is somebody else's. A place outside the file raises exn:fail:user, and a sheet ends where there are too many cells.
(require racket/contract/base racket/list racket/string (only-in racket/vector vector-memv) "../rackmac-compound/main.rkt" "../rackmac-compound/numbers.rkt" "../rackmac-sheets/main.rkt" (only-in "../rackmac-sheets/clock.rkt" as-of-now)
         "../rackmac-sheets/formula.rkt" (only-in "../rackmac-sheets/sheet.rkt" width->pixels height->pixels) (prefix-in drawn: "drawing-records.rkt") (only-in "drawing-records.rkt" refuse) "xls-formula.rkt")
(provide (contract-out
          [check-xls (-> bytes? any)]                                                                 ; quick; exn:fail:user says for the person why it cannot be opened
          [read-xls (->* (bytes?) (#:most-cells exact-positive-integer?) (listof sheet?))]            ; those that show; or exn:fail:user
          [empty-xls-bytes (-> bytes?)]))

(define last-row 65536)
(define last-column 256)
(define max-merges 50000)
(define max-text 200000000)          ; bytes of all that the cells say together

(define (newer? bs) (regexp-match? #rx#"^PK\3\4" bs))
(define (check-xls bs)
  (cond
    [(newer? bs) (void (open-workbook bs))]                    ; one of today's with an old name
    [(regexp-match? #px"^(?:\357\273\277)?\\s*(?i:<(?:!doctype|html|table|meta|[?]xml))" bs) (refuse "This is a web page with the name of a .xls file. Give it a name that ends in .html, and it opens.")]
    [(not (compound-file? bs))
     (refuse (if (regexp-match? #rx#"^\t[\0\2\4\b]" bs) old-one "This is not a .xls file. If it is a list as text, give it a name that ends in .csv, and it opens."))]
    [else
     (define book (book-of bs))
     (define-values (id at long) (record-at book 0))
     (unless (and (= id #x809) (>= long 4) (= (u16 book at) #x0600)) (refuse old-one))
     (let loop ([i 0] [left 50])          ; what says that it needs a password is among the first
       (when (and (> left 0) (< i (bytes-length book)))
         (define-values (id at long) (record-at book i))
         (when (= id #x2F) (refuse password))
         (unless (= id 10) (loop (+ at long) (sub1 left)))))]))
(define old-one "This file is from an Excel before Excel 97. Rackmac cannot read it.")
(define password "This file needs a password. Rackmac cannot open it.")
(define (book-of bs)
  (define c (open-compound bs))
  (when (string? c) (refuse c))
  (when (node-at c '("EncryptedPackage")) (refuse password))
  (define node (node-at c '("Workbook")))
  (cond [node (read-stream c node)]
        [(node-at c '("Book")) (refuse old-one)]
        [else (refuse "This is not a .xls file, though it may be another Office file.")]))

;; Its number, where what it says begins, and how long that is.
(define (record-at bs i)
  (define long (u16 bs (+ i 2)))
  (when (> (+ i 4 long) (bytes-length bs)) (refuse "This file is damaged."))
  (values (u16 bs i) (+ i 4) long))

(define (read-xls bs #:most-cells [most 2000000])
  (check-xls bs)
  (cond
    [(newer? bs) (read-sheets (open-workbook bs) #:most-cells most)]
    [else
     (define book (book-of bs))
     (define g (read-globals book))
     (define-values (shown others) (partition tab-shown? (globals-tabs g)))
     (when (null? shown) (refuse "This file has no sheets that show."))
     ;; formulas use the hidden sheets too; when there is no room for all cells, those that show go first
     (define-values (drafts left)
       (for/fold ([drafts '()] [left most] #:result (values (reverse drafts) left)) ([t (in-list (append shown others))])
         (define d (or (and (tab-shown? t) (read-sheet book t g left)) (with-handlers ([exn:fail:user? (lambda (_) #f)]) (read-sheet book t g left))))
         (values (cons d drafts) (if d (- left (draft-count d)) -1))))
     (define now
       (if (negative? left)       ; not all of it was read
           (for/vector ([d (in-list drafts)]) (and d (draft-sheet d)))
           (as-of-now (for/vector ([d (in-list drafts)]) (draft-sheet d)) #:hidden (for/vector ([d (in-list drafts)]) (list->vector (draft-hidden-rows d)))
                      #:filtered? (for/vector ([d (in-list drafts)]) (draft-filtered? d)) #:date1904? (globals-date1904? g))))
     (with-hidden-sheets (for/list ([_ (in-list shown)] [d (in-list drafts)] [s (in-vector now)]) (finished d s g)) (length others))]))

;; ---- the workbook -------------------------------------------------------------------------------------

(struct tab (name place shown?))
(struct globals (tabs texts looks date1904? names pictures))      ; pictures: number -> bytes, or a sentence that says why it is not shown
(struct font (size bold? italic? underline? strike? color name))

(define (read-globals bs)
  (define-values (tabs texts fonts formats styles palette date1904?) (values '() (vector) '() (hasheqv) '() usual-palette #f))
  (define books '())        ; the newest first: (cons 'own '()) or (cons 'other names)
  (define references #f)
  (define names '())
  (define drawings '())     ; the pieces of the store of pictures, the newest first
  (define last-id #f)
  (let loop ([i 0])
    (when (< i (bytes-length bs))
      (define-values (id at long) (record-at bs i))
      (define end (+ at long))
      (define (text i count) (let-values ([(s _next) (text-at bs i count)]) (string->immutable-string s)))
      (case id
        [(#x85) (when (and (> long 8) (zero? (bytes-ref bs (+ at 5))))       ; no chart and no macros
                  (set! tabs (cons (tab (text (+ at 7) (bytes-ref bs (+ at 6))) (u32 bs at) (zero? (bitwise-and 3 (bytes-ref bs (+ at 4))))) tabs)))]
        [(#xFC) (set! texts (read-texts bs at long))]
        [(#x31) (when (>= long 14)
                  (define flags (u16 bs (+ at 2)))
                  (set! fonts (cons (font (/ (u16 bs at) 20) (>= (u16 bs (+ at 6)) 600) (bitwise-bit-set? flags 1) (not (zero? (bytes-ref bs (+ at 10)))) (bitwise-bit-set? flags 3) (u16 bs (+ at 4))
                                          (if (> long 16) (text (+ at 15) (bytes-ref bs (+ at 14))) ""))
                                    fonts)))]
        [(#x41E) (when (> long 5) (set! formats (hash-set formats (u16 bs at) (text (+ at 4) (u16 bs (+ at 2))))))]
        [(#xE0) (when (>= long 20) (set! styles (cons (subbytes bs at (+ at 20)) styles)))]
        [(#x92) (set! palette (let ([v (vector-copy* usual-palette)])
                                (for ([k (in-range (min 56 (u16 bs at) (quotient (- long 2) 4)))])
                                  (vector-set! v (+ k 8) (apply string-append "#" (for/list ([j 3]) (hex2 (bytes-ref bs (+ at 2 (* 4 k) j)))))))
                                v))]
        [(#x22) (set! date1904? (= 1 (u16 bs at)))]
        [(#x1AE) (set! books (cons (cons (if (and (= long 4) (= (u16 bs (+ at 2)) #x0401)) 'own 'other) '()) books))]
        [(#x23) (when (and (pair? books) (> long 7)) (set! books (cons (cons (car (car books)) (cons (text (+ at 7) (bytes-ref bs (+ at 6))) (cdr (car books)))) (cdr books))))]
        [(#x17) (set! references (for/list ([k (in-range (min (u16 bs at) (quotient (- long 2) 6)))]) (let ([p (+ at 2 (* 6 k))]) (list (u16 bs p) (u16 bs (+ p 2)) (u16 bs (+ p 4))))))]
        [(#x18) (set! names (cons (if (> long 15)
                                      (if (bitwise-bit-set? (u16 bs at) 5) (hash-ref own-names (bytes-ref bs (+ at 15)) "Name") (function-name (text (+ at 14) (bytes-ref bs (+ at 3)))))
                                      "Name") names))]
        [(#xEB) (set! drawings (cons (subbytes bs at end) drawings))]
        [(#x3C) (when (eqv? last-id #xEB) (set! drawings (cons (subbytes bs at end) drawings)))]
        [else (void)])
      (unless (= id #x3C) (set! last-id id))
      (unless (= id 10) (loop end))))
  (define all-tabs (reverse tabs))
  (define tabs-by-place (list->vector all-tabs))
  (define books-by-place (list->vector (reverse books)))
  (define (its-book r) (and (< (first r) (vector-length books-by-place)) (vector-ref books-by-place (first r))))
  (define (name-of k) (and (< k (vector-length tabs-by-place)) (tab-name (vector-ref tabs-by-place k))))
  (define sheet-names
    (for/hasheqv ([r (in-list (or references '()))] [k (in-naturals)])
      (define b (its-book r))
      (define-values (one two) (values (name-of (second r)) (name-of (third r))))
      (values k (and b (eq? (car b) 'own) one two (if (equal? one two) (sheet-prefix one) (sheet-prefix (string-append one ":" two) (and (plain-name? one) (plain-name? two))))))))
  (define others
    (for*/hash ([(r k) (in-indexed* (or references '()))] [b (in-value (its-book r))] #:when (and b (eq? (car b) 'other)) [(n j) (in-indexed* (reverse (cdr b)))])
      (values (cons k (add1 j)) (function-name n))))
  (globals all-tabs texts (read-looks (list->vector (reverse fonts)) formats (reverse styles) palette) date1904? (book-names sheet-names (list->vector (reverse names)) others) (pictures-in (apply bytes-append (reverse drawings)))))
;; Something is wrong with a drawing: then the sheets show without it.
(define-syntax-rule (or-without nothing e ...) (with-handlers ([exn:fail? (lambda (_) nothing)]) (parameterize ([drawn:looked (box drawn:most-records)]) e ...)))
(define (pictures-in bs)
  (or-without (hasheqv) (drawn:stored-pictures bs (drawn:inside bs (drawn:of-type (drawn:inside bs (drawn:record-at bs 0 (bytes-length bs))) #xF001)) #"")))
;; Where the pictures are on a sheet: (list number crop column part-of-it row part-of-it, and the same for the other corner), and whether there is anything else.
(define (placed-in bs)
  (or-without (cons '() #t)
    (define others? #f)
    (define (all rs)
      (append*
       (for/list ([r (in-list rs)])
         (case (drawn:rec-type r)
           [(#xF003) (all (drawn:inside bs r))]
           [(#xF004)
            (define its (drawn:inside bs r))
            (define shape (drawn:of-type its #xF00A))
            (define flags (if (drawn:long? shape 8) (u32 bs (+ (drawn:rec-from shape) 4)) 0))
            (define anchor (drawn:of-type its #xF010))
            (define settings (drawn:of-type its #xF00B))
            (define number
              (and settings
                   (for/or ([k (in-range (drawn:rec-instance settings))])
                     (define at (+ (drawn:rec-from settings) (* 6 k)))
                     (and (<= (+ at 6) (drawn:rec-to settings)) (= #x104 (bitwise-and #x3FFF (u16 bs at))) (u32 bs (+ at 2))))))
            (cond [(or (bitwise-bit-set? flags 0) (bitwise-bit-set? flags 2) (bitwise-bit-set? flags 3)) '()]        ; what a group says of itself, all shapes together, and a deleted one
                  [(and number (= 75 (drawn:rec-instance shape)) (drawn:long? anchor 18)) (list (list* number (shown-crop (drawn:crop-of (drawn:settings bs its (hasheqv)))) (for/list ([k (in-range 1 9)]) (u16 bs (+ (drawn:rec-from anchor) (* 2 k))))))]
                  ;; notes on cells and the arrows of lists are said elsewhere
                  [else (unless (and shape (memv (drawn:rec-instance shape) '(201 202))) (set! others? #t)) '()])]
           [else '()]))))
    (define found (all (append* (for/list ([r (in-list (drawn:records bs 0 (bytes-length bs)))]) (drawn:inside bs r)))))
    (cons found others?)))
(define (in-indexed* l) (in-parallel l (in-naturals)))
(define (vector-copy* v) (let ([new (make-vector (vector-length v))]) (vector-copy! new 0 v) new))
(define own-names (hasheqv 0 "Consolidate_Area" 1 "Auto_Open" 2 "Auto_Close" 3 "Extract" 4 "Database" 5 "Criteria" 6 "Print_Area" 7 "Print_Titles" 8 "Recorder" 9 "Data_Form" 10 "Auto_Activate"
                           11 "Auto_Deactivate" 12 "Sheet_Title" 13 "_FilterDatabase"))
;; Newer functions have a mark before their names, for programs that do not know them.
(define (function-name s) (string->immutable-string (regexp-replace #rx"^(?:_xlfn[._])" s "")))
(define (plain-name? s) (and (regexp-match? #px"^(?:\\p{L}|_)(?:\\p{L}|\\p{N}|[_.])*$" s) (not (regexp-match? #px"^(?i:[a-z]{1,3}[0-9]+|r[0-9]*c?[0-9]*|c[0-9]*)$" s))))
(define (sheet-prefix s [plain? (plain-name? s)]) (if plain? (string-append s "!") (string-append "'" (string-replace s "'" "''") "'!")))

;; The texts of all cells. They are too long for one record, and where one goes on in the next, it says again how its letters are kept. A file that says it has
;; more of them than it has gives those that are there.
(define (read-texts bs at long)
  (define ends (let loop ([i (+ at long)] [ends (list (cons at (+ at long)))])
                 (define-values (id from its) (if (< i (bytes-length bs)) (record-at bs i) (values 0 0 0)))
                 (if (= id #x3C) (loop (+ from its) (cons (cons from (+ from its)) ends)) (reverse ends))))
  (define i at)
  (define end (cdr (car ends)))
  (define others (cdr ends))
  (define (next!) (when (null? others) (refuse "This file is damaged.")) (set! i (car (car others))) (set! end (cdr (car others))) (set! others (cdr others)))
  (define (u8!) (when (= i end) (next!)) (begin0 (bytes-ref bs i) (set! i (add1 i))))
  (define (number! size) (for/fold ([n 0]) ([k (in-range size)]) (+ n (arithmetic-shift (u8!) (* 8 k)))))
  (define (skip! n) (let loop ([n n]) (define here (min n (- end i))) (set! i (+ i here)) (when (> n here) (next!) (loop (- n here)))))
  (void (number! 4))
  (define count (number! 4))
  (define taken 0)
  (define (text!)
    (define letters (number! 2))
    (define flags (u8!))
    (define runs (if (bitwise-bit-set? flags 3) (number! 2) 0))
    (define extra (if (bitwise-bit-set? flags 2) (number! 4) 0))
    (define parts
      (let loop ([left letters] [wide? (odd? flags)] [parts '()])
        (cond
          [(zero? left) (reverse parts)]
          [(= i end) (next!) (define wide? (odd? (u8!))) (loop left wide? parts)]
          [else
           (define size (if wide? 2 1))
           (define here (min left (quotient (- end i) size)))
           (when (zero? here) (refuse "This file is damaged."))
           (define from i)
           (set! i (+ i (* size here)))
           (set! taken (+ taken (* 4 here)))
           (when (> taken max-text) (refuse "This file has more text than can be shown here."))
           (loop (- left here) wide? (cons (if wide? (utf-16->string bs from i) (bytes->string/latin-1 bs #f from i)) parts))])))
    (skip! (+ (* 4 runs) extra))
    (string->immutable-string (if (and (pair? parts) (null? (cdr parts))) (car parts) (string-append* parts))))
  (for/vector ([_ (in-range (min count (quotient (- (bytes-length bs) at) 3)))] #:break (and (= i end) (null? others))) (text!)))

;; ---- looks ----------------------------------------------------------------------------------------------

(define (hex2 n) (let ([s (number->string n 16)]) (if (< n 16) (string-append "0" s) s)))
(define usual-palette
  (let ([first-ones '("#000000" "#ffffff" "#ff0000" "#00ff00" "#0000ff" "#ffff00" "#ff00ff" "#00ffff")])
    (list->vector
     (append first-ones first-ones
             '("#800000" "#008000" "#000080" "#808000" "#800080" "#008080" "#c0c0c0" "#808080" "#9999ff" "#993366" "#ffffcc" "#ccffff" "#660066" "#ff8080" "#0066cc" "#ccccff"
               "#000080" "#ff00ff" "#ffff00" "#00ffff" "#800080" "#800000" "#008080" "#0000ff" "#00ccff" "#ccffff" "#ccffcc" "#ffff99" "#99ccff" "#ff99cc" "#cc99ff" "#ffcc99"
               "#3366ff" "#33cccc" "#99cc00" "#ffcc00" "#ff9900" "#ff6600" "#666699" "#969696" "#003366" "#339966" "#003300" "#333300" "#993300" "#993366" "#333399" "#333333")))))
(define (read-looks fonts formats styles palette)
  (define (color n) (and (< n 64) (vector-ref palette n)))
  (define usual-size (if (> (vector-length fonts) 0) (max 1 (font-size (vector-ref fonts 0))) 10))
  (define parsed (make-hasheqv))
  (define (format-of n) (hash-ref! parsed n (lambda () (let ([code (hash-ref formats n (lambda () (built-in-format n)))]) (if (member (string-downcase code) '("" "general")) general-format (parse-number-format code))))))
  (define all
    (for/list ([x (in-list styles)])
      (define f (let* ([n (u16 x 0)] [n (if (> n 4) (sub1 n) n)]) (and (< n (vector-length fonts)) (vector-ref fonts n))))       ; no font has the number 4
      (define align (bytes-ref x 6))
      (define lines (u16 x 10))
      (define side-colors (u16 x 12))
      (define more (u32 x 14))
      (define fills (u16 x 18))
      (define pattern (arithmetic-shift more -26))
      (define ink (and f (color (font-color f))))
      (look (format-of (u16 x 2)) (and f (font-bold? f)) (and f (font-italic? f)) (and f (font-underline? f)) (and f (font-strike? f))
            (and f (<= 1 (font-size f) 409) (not (= (font-size f) usual-size)) (/ (font-size f) usual-size))
            (and ink (not (string=? ink "#000000")) ink)         ; black is ordinary text, and takes the window's colour
            (and (> pattern 0) (color (bitwise-and (if (= pattern 1) fills (quotient fills 128)) 127)))
            (case (bitwise-and align 7) [(1 5) 'start] [(2 6) 'center] [(3) 'end] [else #f])
            (case (bitwise-and (quotient align 16) 7) [(0) 'top] [(1 3) 'center] [else 'bottom])
            (bitwise-bit-set? align 3)
            (for/list ([side '(left right top bottom)] [style (list (bitwise-and lines 15) (bitwise-and (quotient lines 16) 15) (bitwise-and (quotient lines 256) 15) (quotient lines 4096))]
                       [c (list (bitwise-and side-colors 127) (bitwise-and (quotient side-colors 128) 127) (bitwise-and more 127) (bitwise-and (quotient more 128) 127))]
                       #:when (<= 1 style (length border-kinds)))
              (border side (color c) (list-ref border-kinds (sub1 style))))
            (and f (not (string=? (font-name f) "")) (<= 1 (font-size f) 409) (cons (font-name f) (font-size f))))))
  (list->vector (if (null? all) (list plain-look) all)))
(define (seen? l) (or (look-fill l) (pair? (look-borders l))))

;; ---- a sheet --------------------------------------------------------------------------------------------

;; A sheet as the file has it, with the rows and columns that are hidden, which are also listed. filtered?: whether a filter hides rows. drawings: the bytes of what
;; is drawn on it. count: how many cells it has, one more than most when not all were read.
(struct draft (sheet hidden-rows hidden-columns filtered? drawings count))
(define (read-sheet bs t g most)
  (define texts (globals-texts g))
  (define looks (globals-looks g))
  (define names (globals-names g))
  (define rows (make-hasheqv))            ; row -> its cells, the newest first
  (define count 0)
  (define cut #f)
  (define-values (widths heights row-looks column-looks hidden-rows hidden-columns) (values (hasheqv) (hasheqv) (hasheqv) (hasheqv) '() '()))
  (define drawings '())                   ; the pieces of what is drawn on it, the newest first
  (define filtered? #f)
  (define last-id #f)
  (define-values (width height rest-hidden? frozen? grid-lines? pane merged notes) (values 8.43 12.75 #f #f #t '(0 . 0) '() '()))
  (define (note! words) (unless (member words notes) (set! notes (cons words notes))))
  (define shared (make-hash))             ; (cons row column) of the first cell -> (vector steps extra) or a spread
  (define waiting #f)                     ; the formula cell whose value or shared steps come in the records after it: (vector row column style value steps extra)
  (define (style n) (if (< n (vector-length looks)) n 0))
  (define (put! row column s value formula)
    (cond [(or cut (>= column last-column)) (void)]
          [(>= count most) (set! cut row) (set! count (add1 count))]
          [(or value formula (seen? (vector-ref looks (style s))))
           (set! count (add1 count))
           (hash-update! rows row (lambda (cells) (cons (cell column value (style s) formula) cells)) '())]))
  (define (say-formula v)
    (define-values (row column steps extra) (values (vector-ref v 0) (vector-ref v 1) (vector-ref v 4) (vector-ref v 5)))
    (define made
      (cond
        [(and (>= (bytes-length steps) 5) (memv (bytes-ref steps 0) '(1 2)))
         (define its (hash-ref shared (cons (u16 steps 1) (u16 steps 3)) #f))
         (if (vector? its) (formula-text (vector-ref its 0) (vector-ref its 1) names row column) its)]
        [else (formula-text steps extra names row column)]))
    (unless made (note! "Some formulas cannot be shown here. Their values are shown."))
    made)
  (define (end-waiting!)
    (when waiting
      (define v waiting)
      (set! waiting #f)
      (put! (vector-ref v 0) (vector-ref v 1) (vector-ref v 2) (vector-ref v 3) (say-formula v))))
  ;; for the other cells that have it, which name the first
  (define (share! v what) (hash-set! shared (cons (vector-ref v 0) (vector-ref v 1)) what))
  (define (range-name r1 c1 r2 c2) (format "~a~a:~a~a" (column->letters c1) (add1 r1) (column->letters c2) (add1 r2)))

  (let loop ([i (tab-place t)] [depth 0])
      (when (< i (bytes-length bs))
        (define-values (id at long) (record-at bs i))
        (define end (+ at long))
        (define (more? n) (>= long n))
        (define (text i count) (let-values ([(s _next) (text-at bs i count)]) (and (not (string=? s "")) (string->immutable-string s))))
        (unless (memv id '(6 #x207 #x4BC #x221 #x236 #x3C)) (end-waiting!))
        (define new-depth
          (cond [(= id #x809) (when (= depth 1) (when (and (more? 4) (= (u16 bs (+ at 2)) #x20)) (note! "Charts of a .xls file are not shown."))) (add1 depth)]
                [(= id 10) (sub1 depth)]
                [else depth]))
        (when (or (= id #xEC) (and (= id #x3C) (eqv? last-id #xEC))) (when (= depth 1) (set! drawings (cons (subbytes bs at end) drawings))))
        (unless (= id #x3C) (set! last-id id))
        (when (= depth 1)
          (case id
            [(#xFD) (when (more? 10) (let ([n (u32 bs (+ at 6))]) (unless (< n (vector-length texts)) (note! "Some texts are missing from the file. Their cells are shown empty.")) (put! (u16 bs at) (u16 bs (+ at 2)) (u16 bs (+ at 4)) (and (< n (vector-length texts)) (let ([s (vector-ref texts n)]) (and (not (string=? s "")) s))) #f)))]
            [(#x203) (when (more? 14) (put! (u16 bs at) (u16 bs (+ at 2)) (u16 bs (+ at 4)) (number-at bs (+ at 6)) #f))]
            [(#x27E) (when (more? 10) (put! (u16 bs at) (u16 bs (+ at 2)) (u16 bs (+ at 4)) (short-number (u32 bs (+ at 6))) #f))]
            [(#xBD) (for ([k (in-range (quotient (- long 6) 6))]) (put! (u16 bs at) (+ k (u16 bs (+ at 2))) (u16 bs (+ at 4 (* 6 k))) (short-number (u32 bs (+ at 6 (* 6 k)))) #f))]
            [(#xBE) (for ([k (in-range (quotient (- long 6) 2))]) (put! (u16 bs at) (+ k (u16 bs (+ at 2))) (u16 bs (+ at 4 (* 2 k))) #f #f))]
            [(#x201) (when (more? 6) (put! (u16 bs at) (u16 bs (+ at 2)) (u16 bs (+ at 4)) #f #f))]
            [(#x204 #xD6) (when (more? 9) (put! (u16 bs at) (u16 bs (+ at 2)) (u16 bs (+ at 4)) (text (+ at 8) (u16 bs (+ at 6))) #f))]
            [(#x205) (when (more? 8) (put! (u16 bs at) (u16 bs (+ at 2)) (u16 bs (+ at 4)) (sign-value (bytes-ref bs (+ at 6)) (= 1 (bytes-ref bs (+ at 7)))) #f))]
            [(6)
             (end-waiting!)
             (when (more? 22)
               (define steps-end (min end (+ at 22 (u16 bs (+ at 20)))))
               (define value
                 (if (= (u16 bs (+ at 12)) #xFFFF)
                     (case (bytes-ref bs (+ at 6)) [(1) (sign-value (bytes-ref bs (+ at 8)) #f)] [(2) (sign-value (bytes-ref bs (+ at 8)) #t)] [else #f])
                     (number-at bs (+ at 6))))
               (set! waiting (vector (u16 bs at) (u16 bs (+ at 2)) (u16 bs (+ at 4)) value (subbytes bs (+ at 22) steps-end) (subbytes bs steps-end end))))]
            [(#x207) (when (and waiting (more? 3)) (vector-set! waiting 3 (long-text bs at long)))]
            [(#x4BC) (when (and waiting (more? 10)) (share! waiting (let ([e (min end (+ at 10 (u16 bs (+ at 8))))]) (vector (subbytes bs (+ at 10) e) (subbytes bs e end)))))]
            [(#x221)
             (when (and waiting (more? 14))
               (define e (min end (+ at 14 (u16 bs (+ at 12)))))
               (define words (formula-text (subbytes bs (+ at 14) e) (subbytes bs e end) names (vector-ref waiting 0) (vector-ref waiting 1)))
               (share! waiting (and words (spread words (string->immutable-string (range-name (u16 bs at) (bytes-ref bs (+ at 4)) (u16 bs (+ at 2)) (bytes-ref bs (+ at 5))))))))]
            [(#x208)
             (when (more? 16)
               (define-values (row flags) (values (u16 bs at) (u16 bs (+ at 12))))
               (when (bitwise-bit-set? flags 5) (set! hidden-rows (cons row hidden-rows)))
               ;; as Excel left it, whether a person or it chose the height
               (unless (bitwise-bit-set? (u16 bs (+ at 6)) 15) (set! heights (hash-set heights row (height->pixels (/ (bitwise-and #x7FFF (u16 bs (+ at 6))) 20)))))
               (when (bitwise-bit-set? flags 7) (set! row-looks (hash-set row-looks row (style (bitwise-and 4095 (u16 bs (+ at 14))))))))]
            [(#x7D)
             (when (more? 10)
               (define its-look (style (u16 bs (+ at 6))))
               (for ([c (in-inclusive-range (u16 bs at) (min (sub1 last-column) (u16 bs (+ at 2))))])
                 (set! widths (hash-set widths c (width->pixels (/ (u16 bs (+ at 4)) 256))))
                 (when (seen? (vector-ref looks its-look)) (set! column-looks (hash-set column-looks c its-look)))
                 (when (odd? (u16 bs (+ at 8))) (set! hidden-columns (cons c hidden-columns)))))]
            [(#x55) (when (more? 2) (set! width (+ 0.71 (min 255 (u16 bs at)))))]
            [(#x99) (when (more? 2) (set! width (/ (u16 bs at) 256)))]
            [(#x225) (when (more? 4) (set! rest-hidden? (bitwise-bit-set? (u16 bs at) 1)) (set! height (/ (u16 bs (+ at 2)) 20)))]
            [(#x23E) (when (more? 2) (set! frozen? (bitwise-bit-set? (u16 bs at) 3)) (set! grid-lines? (bitwise-bit-set? (u16 bs at) 1)))]
            [(#x41) (when (more? 4) (set! pane (cons (u16 bs (+ at 2)) (u16 bs at))))]
            [(#xE5)
             (for ([k (in-range (min (u16 bs at) (quotient (- long 2) 8)))] #:when (< (length merged) max-merges))
               (define p (+ at 2 (* 8 k)))
               (define-values (r1 r2 c1 c2) (values (u16 bs p) (u16 bs (+ p 2)) (u16 bs (+ p 4)) (u16 bs (+ p 6))))
               (when (and (<= r1 r2) (<= c1 c2 (sub1 last-column)) (or (< r1 r2) (< c1 c2))) (set! merged (cons (merge r1 c1 r2 c2) merged))))]
            [(#x9B) (set! filtered? #t)]
            [(#x1B0) (note! "Colours that depend on values (conditional formatting) are not shown.")]
            [else (void)]))
        (unless (<= new-depth 0) (loop end new-depth))))
  (end-waiting!)

  (define lines
    (for/vector ([row (in-list (sort (hash-keys rows) <))])
      (define its (reverse (hash-ref rows row)))
      (line row (list->vector (if (for/and ([a (in-list its)] [b (in-list (cdr its))]) (< (cell-column a) (cell-column b))) its (one-each its))))))
  (define merges (apart merged))
  (define row-count (max (if (zero? (vector-length lines)) 0 (add1 (line-row (vector-ref lines (sub1 (vector-length lines))))))
                         (for/fold ([n 0]) ([m (in-list merges)]) (max n (add1 (merge-bottom m))))))
  (define column-count (max (for/fold ([n 0]) ([l (in-vector lines)]) (define its (line-cells l)) (max n (add1 (cell-column (vector-ref its (sub1 (vector-length its)))))))
                            (for/fold ([n 0]) ([m (in-list merges)]) (max n (add1 (merge-right m))))))
  (define hidden-now (remove-duplicates (sort hidden-columns <)))
  (define near (+ column-count 50 (length hidden-now)))        ; what is said of columns further on is about nothing that shows
  (define (by-column h) (for/hasheqv ([(c v) (in-hash h)] #:when (< c near)) (values c v)))
  (define s
    (make-sheet (tab-name t) lines row-count column-count looks #:widths (by-column widths) #:heights (for/hasheqv ([(r h) (in-hash heights)] #:unless (= h (height->pixels height))) (values r h)) #:width (width->pixels width) #:height (height->pixels height)
           #:row-looks row-looks #:column-looks (by-column column-looks) #:most-rows (if rest-hidden? row-count last-row) #:most-columns last-column
           #:frozen-rows (if frozen? (min 30 (car pane) row-count) 0) #:frozen-columns (if frozen? (min last-column (cdr pane)) 0)
           #:merges (make-merges merges) #:date1904? (globals-date1904? g) #:grid-lines? grid-lines?
           #:notes (append (if cut (list (format "The sheet is too large to be shown whole: it ends at row ~a. The file has all of it." (add1 cut))) '()) (reverse notes))))
  (draft s (remove-duplicates (sort hidden-rows <)) hidden-now filtered? (apply bytes-append (reverse drawings)) count))
;; What a person sees of it, with the pictures that lie on it.
(define (finished d s g)
  (define whole (with-hidden s (draft-hidden-rows d) (draft-hidden-columns d)))
  (define drawn (if (equal? (draft-drawings d) #"") (cons '() #f) (placed-in (draft-drawings d))))
  (struct-copy sheet whole
               [pictures (for*/list ([p (in-list (take-up-to (car drawn) most-pictures))] [its (in-value (place-picture whole p (hash-ref (globals-pictures g) (car p) #f)))] #:when its) its)]
               [notes (append (sheet-notes whole) (if (cdr drawn) '("Shapes on this sheet are not shown.") '()))]))
(define most-pictures 200)
(define (take-up-to l n) (if (or (null? l) (zero? n)) '() (cons (car l) (take-up-to (cdr l) (sub1 n)))))
;; The corners are said in 1024ths of a column and 256ths of a row.
(define (place-picture s place picture)
  (define crop (cadr place))
  (define-values (left dx top dy right dx* bottom dy*) (apply values (cddr place)))
  (define (gone hidden i) (visible-index hidden i))
  (define (gone? hidden i) (and (vector-memv i hidden) #t))
  (define (long first part last part* size)      ; between two lines, in pixels; hidden ones have no size
    (- (+ (for/sum ([i (in-range first last)]) (size i)) part*) part))
  (define (wide i) (if (gone? (sheet-hidden-columns s) i) 0 (hash-ref (sheet-widths s) (gone (sheet-hidden-columns s) i) (sheet-width s))))
  (define (high i) (if (gone? (sheet-hidden-rows s) i) 0 (hash-ref (sheet-heights s) (gone (sheet-hidden-rows s) i) (sheet-height s))))
  (define (part size i n most) (* (size i) (/ (min n most) most)))
  (define-values (w h) (values (long left (part wide left dx 1024) (min last-column right) (part wide right dx* 1024) wide) (long top (part high top dy 256) (min last-row bottom) (part high bottom dy* 256) high)))
  (define (held v) (inexact->exact (round (max 8 (min 4000 v)))))
  (and picture (> w 0) (> h 0)
       (placed-picture picture "" (gone (sheet-hidden-rows s) top) (gone (sheet-hidden-columns s) left) (held w) (held h) crop)))
;; Less than nothing is a margin round the picture, which is left out.
(define (shown-crop crop) (and crop (let ([cuts (for/list ([n (in-list crop)]) (max 0 n))]) (and (ormap positive? cuts) (< (+ (first cuts) (third cuts)) 0.99) (< (+ (second cuts) (fourth cuts)) 0.99) cuts))))
;; Some programs write an empty cell with its look and then the cell itself: of those in one place the last that has something in it counts. In: the oldest first.
(define (one-each cells)
  (define-values (full empty) (partition (lambda (c) (or (cell-value c) (cell-formula c))) (reverse cells)))
  (remove-duplicates (sort (append full empty) < #:key cell-column) #:key cell-column))
;; Ranges that overlap, which only a damaged file has: the one that begins higher stays.
(define (apart all)
  (define taken (make-vector last-column -1))       ; column -> the last row that a merged range has there
  (for/list ([m (in-list (sort (reverse all) < #:key merge-top))]
             #:when (for/and ([c (in-inclusive-range (merge-left m) (merge-right m))]) (< (vector-ref taken c) (merge-top m))))
    (for ([c (in-inclusive-range (merge-left m) (merge-right m))]) (vector-set! taken c (merge-bottom m)))
    m))

(define (number-at bs i)
  (define n (floating-point-bytes->real bs #f i (+ i 8)))
  (cond [(not (rational? n)) '|#NUM!|]
        [(and (integer? n) (< (abs n) 1e15)) (inexact->exact n)]
        [else n]))
;; A number in 30 bits: a whole one, or the first half of any other; and perhaps a hundred times what is meant.
(define (short-number n)
  (define kept (bitwise-and n #xFFFFFFFC))
  (define v (if (bitwise-bit-set? n 1)
                (let ([k (quotient kept 4)]) (if (>= k #x20000000) (- k #x40000000) k))
                (floating-point-bytes->real (integer->integer-bytes (arithmetic-shift kept 32) 8 #f #f) #f)))
  (define its (if (odd? n) (if (exact? v) (/ v 100) (/ v 100.0)) v))
  (cond [(not (rational? its)) '|#NUM!|] [(integer? its) (inexact->exact its)] [else (exact->inexact its)]))
(define (sign-value n error?) (if error? (string->symbol (hash-ref errors n "#N/A")) (if (zero? n) 'FALSE 'TRUE)))
;; What a formula gave as text, which goes on in the records after it when it is long.
(define (long-text bs at long)
  (define letters (u16 bs at))
  (define out
    (let loop ([i (+ at 2)] [end (+ at long)] [left letters] [parts '()])
      (cond
        [(or (zero? left) (>= i end)) (reverse parts)]
        [else
         (define wide? (odd? (bytes-ref bs i)))
         (define here (min left (quotient (- end i 1) (if wide? 2 1))))
         (define-values (s _next) (text-at bs i here))
         (define-values (id from its) (if (< end (bytes-length bs)) (record-at bs end) (values 0 0 0)))
         (if (and (> left here) (= id #x3C)) (loop from (+ from its) (- left here) (cons s parts)) (reverse (cons s parts)))])))
  (define s (string-append* out))
  (and (not (string=? s "")) (string->immutable-string s)))

;; A file with one sheet and nothing in it.
(define (empty-xls-bytes)
  (define (n2 n) (integer->integer-bytes n 2 #f #f))
  (define (record id . said) (let ([b (apply bytes-append said)]) (bytes-append (n2 id) (n2 (bytes-length b)) b)))
  (define (begins kind) (record #x809 (n2 #x600) (n2 kind) (make-bytes 12 0)))
  (define end (record 10))
  (define (globals place) (bytes-append (begins 5) (record #x85 (integer->integer-bytes place 4 #f #f) (bytes 0 0 6 0) #"Sheet1") end))
  (write-compound (list (cons "Workbook" (bytes-append (globals (bytes-length (globals 0))) (begins 16) end)))))
