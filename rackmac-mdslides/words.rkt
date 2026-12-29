#lang racket/base
;; Typing on a Markdown deck's slide (docs/SLIDES.md, "Changing a slide"): what becomes of the note when a person changes the words of a shape on it.
;;
;; What the person sees is what they get: a star that is typed is a star on the slide, and what is bold stays bold. So the note is changed at the letters that differ, in the
;; way that needs the fewest marks, then read again, and only taken when the slide says what it should and everything else on it is as it was.
(require racket/contract/base racket/list racket/string (only-in "../rackmac-markdown/main.rkt" apply-edits front-matter-field-edit) "main.rkt" "places.rkt")
(provide
 (contract-out
  ;; The slides that are written in the note, and what of the note each has; a title slide that its first lines make is not among them.
  [slide-chunk (-> md-deck? exact-nonnegative-integer? (or/c #f md-chunk?))]              ; by its place in the deck, from 0
  [title-slide-made? (-> md-deck? boolean?)]
  ;; first: the id of the first block of the shape. shown: its words as the person had them. -> its lines, or #f when the slide says something else now.
  [shape-lines (-> (listof line?) any/c string? (or/c #f (listof line?)))]
  ;; Where these places in the words shown are in the note, for the caret or what is selected.
  [shape-place (-> (listof line?) string? exact-nonnegative-integer? exact-nonnegative-integer? (cons/c exact-nonnegative-integer? exact-nonnegative-integer?))]
  ;; The note with other words there, or in words for the person why not.
  [with-shape-words (-> md-deck? exact-nonnegative-integer? any/c string? string? string?)]
  [refuse (->* (string?) () #:rest (listof any/c) none/c)]
  [note-break (-> string? string?)]                                     ; "\n" or "\r\n"
  [with-field (-> string? string? string? string?)]                     ; the note with a field of its first lines set
  [text-spliced (-> string? (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?)) string?)]))

(define (refuse words . arguments) (raise-user-error (apply format words arguments)))
(define moved-on "The slide has changed since. Try it again.")
(define not-here "These words cannot be written so in a Markdown slide. Change them in the note's text.")

(define (title-slide-made? t) (and (eq? (md-deck-mode t) 'pandoc) (string? (field-of t "title"))))
(define (field-of t key) (let ([e (assoc key (md-deck-fields t))]) (and e (cdr e))))
(define (slide-chunk t index)
  (define i (if (title-slide-made? t) (sub1 index) index))
  (define all (md-deck-slide-chunks t))
  (and (<= 0 i) (< i (length all)) (list-ref all i)))
(define (note-break text) (if (regexp-match? #rx"\r\n" text) "\r\n" "\n"))
(define (with-field text key value) (apply-edits text (list (front-matter-field-edit text key value))))
(define (text-spliced text edits)
  (define-values (pieces at)
    (for/fold ([pieces '()] [at 0]) ([e (in-list (sort edits (lambda (a b) (or (< (first a) (first b)) (and (= (first a) (first b)) (< (second a) (second b)))))))])
      (define from (max at (first e)))
      (values (list* (third e) (substring text at from) pieces) (max from (second e)))))
  (string-append* (reverse (cons (substring text at) pieces))))

;; ---- which lines a shape has ------------------------------------------------------------------------

;; Markdown has no empty paragraph, and shows no spaces at the ends of a line. While a person types there are both, so words are compared without them.
(define (lines-in s) (string-split s "\n" #:trim? #f))
(define (blank-words? s) (string=? (string-trim s) ""))
(define (same-line? shown l) (string=? (string-trim shown) (string-trim (line-words l))))
;; For each line shown, how many of the shape's lines come before it, and whether it is one of those itself; or #f. The number of lines that were found comes last.
(define (aligned shown ls)
  (define-values (found left n)
    (for/fold ([found '()] [ls ls] [n 0]) ([s (in-list (if (null? shown) '("") shown))])
      #:break (not found)
      (cond [(and (pair? ls) (same-line? s (car ls))) (values (cons (cons n #t) found) (cdr ls) (add1 n))]
            [(blank-words? s) (values (cons (cons n #f) found) ls n)]
            [else (values #f ls n)])))
  (and found (reverse (cons n found))))
(define (shape-lines all first-id shown)
  (define from (member first-id all (lambda (id l) (equal? id (line-id l)))))
  (define its (and from (aligned (lines-in shown) from)))
  (and its (positive? (last its)) (take from (last its))))

(define (leading s) (- (string-length s) (string-length (string-trim s #:right? #f))))
(define (shape-place ls shown from to)
  (define all (lines-in shown))
  (define its (or (aligned all ls) '(0)))
  ;; at: in the words shown -> the line and the letter there; one that is not in the note is at the end of the line before
  (define (find at)
    (let on ([ss all] [is its] [at at])
      (define-values (s i) (values (if (null? ss) "" (car ss)) (car is)))
      (cond [(and (pair? ss) (pair? (cdr ss)) (> at (string-length s))) (on (cdr ss) (cdr is) (- at (string-length s) 1))]
            [(and (pair? i) (cdr i))
             (define l (list-ref ls (car i)))
             (cons l (max 0 (min (vector-length (line-letters l)) (+ (- at (leading s)) (leading (line-words l))))))]
            [else (define l (list-ref ls (max 0 (sub1 (if (pair? i) (car i) i))))) (cons l (vector-length (line-letters l)))])))
  (define (before p) (let ([ls (line-letters (car p))]) (if (or (zero? (cdr p)) (zero? (vector-length ls))) (line-from (car p)) (letter-to (vector-ref ls (sub1 (cdr p)))))))
  (define (after p) (let ([ls (line-letters (car p))]) (if (< (cdr p) (vector-length ls)) (letter-from (vector-ref ls (cdr p))) (before p))))
  (cond [(= from to) (define at (before (find from))) (cons at at)]
        [else (define-values (a b) (values (after (find from)) (before (find to)))) (cons (min a b) (max a b))]))

;; ---- a change ---------------------------------------------------------------------------------------

(define (with-shape-words t index first-id shown wanted)
  (cond
    [(string? first-id) (with-first-lines t shown wanted)]
    [else
     (define c (or (slide-chunk t index) (refuse moved-on)))
     (define all (slide-lines t c))
     (define ls (or (shape-lines all first-id shown) (refuse moved-on)))
     (define raw? (and (memq (line-kind (car ls)) '(code comment)) #t))
     (when (and (one-line? (car ls)) (regexp-match? #rx"\n" (string-trim wanted))) (refuse "There is room for one line here."))
     (when (and (eq? (line-kind (car ls)) 'comment) (regexp-match? #rx"--+>|<!--" wanted)) (refuse not-here))
     (define exact? (eq? (line-kind (car ls)) 'code))
     (define old (map line-words ls))
     (define new (if raw? (lines-in wanted) (kept-lines (lines-in wanted) ls)))
     (define-values (before after)
       (let ([n (index-of all (car ls) eq?)]) (values (take all n) (drop all (+ n (length ls))))))
     (define others (cons (map seen before) (map seen after)))
     (define photos (map photo-dest (slide-photos t c)))
     (define text (md-deck-text t))
     (define (as-wanted? made)
       (define again (read-md-deck made))
       (define its (and again (= (length (md-deck-slide-chunks again)) (length (md-deck-slide-chunks t))) (slide-chunk again index)))
       (and its
            (string=? (substring made (md-chunk-end its)) (substring text (md-chunk-end c)))
            (equal? (map photo-dest (slide-photos again its)) photos)
            (let ([now (map seen (slide-lines again its))])
              (define-values (a b) (values (length before) (length after)))
              (and (>= (length now) (+ a b))
                   (equal? (take now a) (car others))
                   (equal? (take-right now b) (cdr others))
                   (equal? (said (drop-right (drop now a) b) exact?) (said new exact?))))))
     (define-values (from to words) (difference (string-join old "\n") (string-join new "\n")))
     (cond
       [(and (= from to) (string=? words "")) text]
       [else (or (for/or ([make (in-list (ways text ls from to words raw?))]) (define made (make)) (and made (as-wanted? made) made))
                 (refuse not-here))])]))
(define (seen l) (if (eq? (line-kind l) 'code) (line-words l) (string-trim (line-words l))))
(define (said lines exact?) (if exact? lines (filter (lambda (s) (not (string=? s ""))) (map string-trim lines))))

;; What of the lines that are wanted is to be in the note: an empty one only among the items of a list. A line without words that the shape begins with stays, as a title's.
(define (kept-lines wanted ls)
  (define items? (eq? (line-kind (last ls)) 'item))
  (define cell? (eq? (line-kind (car ls)) 'cell))      ; the spaces after its words are the table's
  (define all (map (lambda (s) (string-trim s #:right? cell?)) wanted))
  (define kept (filter (lambda (s) (or items? (not (blank-words? s)))) all))
  (if (null? kept) '("") kept))

;; The one stretch in which the two differ: from, to, and what is to be there instead.
(define (difference old new)
  (define-values (n m) (values (string-length old) (string-length new)))
  (define same (let on ([i 0]) (if (and (< i n) (< i m) (char=? (string-ref old i) (string-ref new i))) (on (add1 i)) i)))
  (define after (let on ([i 0]) (if (and (< i (- (min n m) same)) (char=? (string-ref old (- n i 1)) (string-ref new (- m i 1)))) (on (add1 i)) i)))
  (values same (- n after) (substring new same (- m after))))

;; Thunks that each give a note, or #f, the one that is best first.
(define (ways text ls from to words raw?)
  (define (find-place at)          ; -> the number of the line, and of the letter in it
    (let on ([rest ls] [i 0] [at at])
      (define long (vector-length (line-letters (car rest))))
      (if (or (<= at long) (null? (cdr rest))) (values i at) (on (cdr rest) (add1 i) (- at long 1)))))
  (define-values (i a) (find-place from))
  (define-values (j b) (find-place to))
  (define-values (first-l last-l) (values (list-ref ls i) (list-ref ls j)))
  (define new (lines-in (if (string=? words "") " " words)))
  (define typed (if (string=? words "") '("") new))
  (define whole-lines? (and (< i j) (zero? a) (zero? b) (string=? words "")))
  (cond
    [whole-lines? (list (lambda () (text-spliced text (list (list (line-outer first-l) (line-outer last-l) ""))))
                        (lambda () (cut-and-put text ls i a j b (line-from first-l) '() '("") raw?)))]
    [else
     (define places (places-for first-l a (> to from) (pair? (cdr typed))))
     (append
      (for*/list ([escape (in-list (if raw? (list values) (list values escaped all-escaped)))] [p (in-list places)])
        (lambda () (cut-and-put text ls i a j b (car p) (cdr p) (map escape typed) raw?)))
      ;; what was there may only now, with what is typed, look like marks
      (if (or raw? (= (vector-length (line-letters first-l)) 0)) '()
          (list (lambda ()
                  (define at (vector->list (vector-copy* (line-letters first-l) 0 a)))
                  (define head (for/list ([l (in-list at)] #:when (and (= (- (letter-to l) (letter-from l)) 1) (escaped? (letter-char l)) (not (memq 'code (map mark-kind (letter-path l)))))) (list (letter-from l) (letter-from l) "\\")))
                  (cut-and-put text ls i a j b (car (first places)) (cdr (first places)) (map all-escaped typed) raw? head)))))]))
(define (vector-copy* v from to) (for/vector ([x (in-vector v from to)]) x))

;; Where new letters can go, each with the marks round that place, the outermost first: beside the letter before them, and so looking like it, or outside of marks that end or
;; begin there. A link is not made longer, and where lines are to be cut, a mark that ends there is left alone.
(define (places-for l a replaces? cuts?)
  (define ls (line-letters l))
  (define n (vector-length ls))
  (define (out-of path ends? from-mark)       ; the places going outward from inside all of path
    (let on ([path path])
      (cond [(null? path) '()]
            [(ends? (last path)) (cons (cons (from-mark (last path)) (drop-right path 1)) (on (drop-right path 1)))]
            [else '()])))
  (define (last-in? m) (not (for/or ([k (in-vector ls a)]) (memq m (letter-path k)))))
  (define (first-in? m) (not (for/or ([k (in-vector ls 0 a)]) (memq m (letter-path k)))))
  (cond
    [(zero? n) (list (cons (line-from l) '()))]
    [(and replaces? (< a n)) (define k (vector-ref ls a)) (cons (cons (letter-from k) (letter-path k)) (out-of (letter-path k) first-in? mark-from))]
    [(zero? a) (define k (vector-ref ls 0)) (reverse (cons (cons (letter-from k) (letter-path k)) (out-of (letter-path k) (lambda (_) #t) mark-from)))]
    [else
     (define k (vector-ref ls (sub1 a)))
     (define all (cons (cons (letter-to k) (letter-path k)) (out-of (letter-path k) last-in? mark-to)))
     (define (link? p) (memq (if (null? (cdr p)) #f (mark-kind (last (cdr p)))) '(link address)))
     (cond [cuts? (reverse all)] [else (append (filter (lambda (p) (not (link? p))) all) (filter link? all))])]))

;; The note without the letters from the a-th of line i to the b-th of line j, and with these lines at `at`. extra: other edits.
(define (cut-and-put text ls i a j b at path typed raw? [extra '()])
  (define-values (first-l last-l) (values (list-ref ls i) (list-ref ls j)))
  (define gone
    (append*
     (for/list ([l (in-list ls)] [n (in-naturals)] #:when (<= i n j))
       (for/list ([k (in-vector (line-letters l) (if (= n i) a 0) (if (= n j) b (vector-length (line-letters l))))]) k))))
  (define all (append-map (lambda (l) (vector->list (line-letters l))) ls))
  (define-values (left-marks gone-marks)
    (let ([is-gone (for/hasheq ([k (in-list gone)]) (values k #t))])
      (values (remove-duplicates (append path (append-map letter-path (filter (lambda (k) (not (hash-ref is-gone k #f))) all))) eq?)
              (remove-duplicates (append-map letter-path gone) eq?))))
  (define empty-marks (filter (lambda (m) (not (or (memq m left-marks) (mark-picture? m)))) gone-marks))
  (define cuts
    (append (for/list ([k (in-list gone)]) (list (letter-from k) (letter-to k)))
            (append-map (lambda (m) (list (list (mark-from m) (mark-inner-from m)) (list (mark-inner-to m) (mark-to m)))) empty-marks)
            ;; what is between two lines, with the mark of the item that is gone
            (for/list ([l (in-list ls)] [next (in-list (append (cdr ls) (list #f)))] [n (in-naturals)] #:when (and next (<= i n) (< n j))) (list (line-to l) (line-from next)))))
  (define break (note-break text))
  (define between (and (pair? (cdr typed)) (separator text first-l break)))
  (define (part from to) (substring text from to))
  (define ends (string-append* (for/list ([m (in-list (reverse path))]) (part (mark-inner-to m) (mark-to m)))))
  (define starts (string-append* (for/list ([m (in-list path)]) (part (mark-from m) (mark-inner-from m)))))
  (cond
    [(and (pair? (cdr typed)) (or (not between) (memq 'address (map mark-kind path)))) #f]
    [else
     (define put (string-join typed (string-append ends (or between "") starts)))
     (text-spliced text (append extra (map (lambda (c) (append c '(""))) (merged (outside cuts at))) (if (string=? put "") '() (list (list at at put)))))]))
;; So that what is put in is not in the middle of what goes.
(define (outside cuts at) (append-map (lambda (c) (if (< (first c) at (second c)) (list (list (first c) at) (list at (second c))) (list c))) cuts))
(define (merged cuts)
  (for/fold ([out '()] #:result (reverse out)) ([c (in-list (sort (filter (lambda (c) (< (first c) (second c))) cuts) < #:key first))])
    (if (and (pair? out) (< (first c) (second (car out)))) (cons (list (first (car out)) (max (second c) (second (car out)))) (cdr out)) (cons c out))))

;; What stands between a line and a new one below it that looks like it, or #f.
(define (separator text l break)
  (define at (line-outer l))
  (define start (let on ([i at]) (if (or (zero? i) (char=? (string-ref text (sub1 i)) #\newline)) i (on (sub1 i)))))
  ;; the same again, with spaces for the marks of the items that it is in
  (define margin (list->string (for/list ([c (in-string (substring text start at))]) (if (memv c '(#\> #\tab)) c #\space))))
  (define empty (string-append (string-trim margin #:left? #f) break))
  (case (line-kind l)
    [(item)
     (define its (substring text at (line-from l)))
     (define m (regexp-match #px"^([-+*]|[0-9]+)([.)]?)([ \t]*)(\\[[^]]\\][ \t]*)?" its))
     (define number (and m (string->number (second m))))
     (define mark (and m (string-append (if number (number->string (add1 number)) (second m)) (third m) (if (string=? (fourth m) "") " " (fourth m)) (if (fifth m) "[ ] " ""))))
     (and m (string-append break (if (line-loose? l) empty "") margin mark))]
    [(text) (string-append break empty margin)]
    [(code) (string-append break margin)]
    [(comment) break]
    [else #f]))

;; What could be marks, with a stroke before it: those inside of a line, or with those that only mean something where a line begins.
(define (escaped? c) (and (memv c (string->list "\\`*_[]<>#~|&!+-.():=")) #t))
(define ((escaper these) s) (string-append* (for/list ([c (in-string s)]) (if (memv c these) (string #\\ c) (string c)))))
(define escaped (escaper (string->list "\\`*_[]<>~|&")))
(define all-escaped (escaper (string->list "\\`*_[]<>#~|&!+-.():=")))

;; ---- the title slide of a note's first lines ----------------------------------------------------------

(define first-fields '("subtitle" "author" "date"))
(define (with-first-lines t shown wanted)
  (define title? (equal? (string-trim shown) (string-trim (or (field-of t "title") ""))))
  (define its (filter (lambda (key) (let ([v (field-of t key)]) (and (string? v) (not (string=? v ""))))) first-fields))
  (define keys (if title? '("title") its))
  (define new (map string-trim (filter (lambda (s) (not (blank-words? s))) (lines-in wanted))))
  (unless (or title? (equal? (map string-trim (lines-in shown)) (map (lambda (k) (string-trim (field-of t k))) its))) (refuse moved-on))
  (when (and title? (null? new)) (refuse "This title is the note's. Delete the slide's title in the note's text."))
  (when (> (length new) (length keys)) (refuse "There is room for ~a here." (if (= (length keys) 1) "one line" (format "~a lines" (length keys)))))
  (for/fold ([text (md-deck-text t)]) ([key (in-list keys)] [i (in-naturals)])
    (define value (if (< i (length new)) (list-ref new i) ""))
    (if (equal? value (field-of t key)) text (with-field text key value))))
