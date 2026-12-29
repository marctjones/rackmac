#lang racket/base
;; What the program that reads PDF files answered, made into values (docs/PDF.md, section 2). Its answers are not to be trusted, so each is looked at whole: what
;; is not as it has to be gives #f, and whoever asked ends the program.
;;
;; Every place is in points, a 72nd of an inch, from the left and the top of the page as it shows, turned and cut as the file says.
(require racket/contract/base (only-in json json-null) racket/list racket/match racket/string "wire.rkt")
(define count/c exact-nonnegative-integer?)
(define change-kind/c (or/c 'highlight 'note))
(define signatures/c (or/c 'none 'kept 'broken))
(define size/c (cons/c (>/c 0) (>/c 0)))
(define place/c (list/c 'place count/c (or/c #f real?)))
(provide
 (contract-out
  ;; What is in places was looked at when it came (wire.rkt), and not again here: it is read for each letter, and this is asked each time.
  [struct pdf-words ([text string?] [places (and/c vector? immutable?)])]
  [struct pdf-link ([boxes (listof (list/c real? real? real? real?))] [target (or/c place/c (list/c 'address string?) 'other)])]
  [struct pdf-heading ([level exact-positive-integer?] [title string?] [page count/c] [top (or/c #f real?)])]
  ;; sizes: of the pages. asks-not: what the file's author asks readers not to do. It protects nothing: whoever shows the file decides what to make of it.
  ;; labels: the names that the file gives its pages, such as iv, "" for one without; #f when it gives none. turns?: whether pages can be asked for turned. changes: what can be
  ;; done to this file, of what Rackmac knows how to ask. unrestrict?: whether a copy without its restrictions can be written.
  [struct pdf-opened ([sizes (vectorof size/c #:immutable #t)] [asks-not (listof (or/c 'copy 'print 'annotate 'fill 'arrange))] [labels (or/c #f (vectorof string? #:immutable #t))] [turns? boolean?] [changes (listof change-kind/c)] [unrestrict? boolean?])]
  [answer->opened (-> hash? (or/c #f pdf-opened?))]
  ;; A highlight, a note or something else that somebody put on a page. name: the program's, or the one that a change gave it. color: #rrggbb.
  [struct pdf-mark ([name string?] [kind (or/c 'highlight 'note 'underline 'strike 'other)] [boxes (listof (list/c real? real? real? real?))] [text string?] [author string?] [color (or/c #f string?)] [when (or/c #f string?)] [reply-to (or/c #f string?)])]
  [answer->marks (-> hash? (or/c #f (listof pdf-mark?)))]
  ;; What the file is after its changes. pages: the ones that show something else now, or #f for all. signatures: what becomes of those in the file.
  [struct pdf-changed ([sizes (vectorof size/c #:immutable #t)] [labels (or/c #f (vectorof string? #:immutable #t))] [pages (or/c #f (listof count/c))] [signatures signatures/c])]
  [answer->changed (-> hash? (or/c #f pdf-changed?))]
  ;; Which change could not be made, from 0, and why: a word of docs/PDF.md, or #f.
  [struct pdf-refused ([change count/c] [why (or/c #f string?)])]
  [answer->refused (-> hash? (or/c #f pdf-refused?))]
  ;; old-content?: what was removed or replaced can still be read in it.
  [struct pdf-saved ([bytes bytes?] [signatures signatures/c] [old-content? boolean?])]
  [answer->saved (-> hash? bytes? (or/c #f pdf-saved?))]
  ;; The same for a copy without restrictions: #f where the answer does not say that they are gone, as of a program that passed over the word.
  [answer->unrestricted (-> hash? bytes? (or/c #f pdf-saved?))]
  ;; A change as plain data. The places are the page's as the file has it, without a turn for reading; when is UTC, such as "2026-12-29T14:05:00Z"; author is who made it, or #f.
  ;;   (list 'highlight name page boxes color text when author)    (list 'note name page x y text when author)
  ;;   (list 'set-mark name text when)    (list 'remove-mark name)
  [pdf-change? (-> any/c boolean?)]
  [change->question (-> pdf-change? hash?)]
  [answer->pages (-> hash? (or/c #f (vectorof size/c #:immutable #t)))]
  [answer->words (-> hash? bytes? (or/c #f pdf-words?))]
  ;; A text with the letters that a keyboard types, where it has the shapes that they take when joined.
  [plain-letters (-> string? string?)]
  [answer->links (-> hash? count/c (or/c #f (listof pdf-link?)))]             ; given how many pages there are
  [answer->outline (-> hash? count/c (or/c #f (listof pdf-heading?)))]
  [most-pages count/c]))

(struct pdf-opened (sizes asks-not labels turns? changes unrestrict?) #:transparent)
;; places: of the letter number i of the text its left, top, right and bottom, at 4i.
(struct pdf-words (text places) #:transparent)
;; target: a page, from 0, with how far down it, if the file says; an address as the file has it, which nothing has checked; or something that is not followed.
(struct pdf-link (boxes target) #:transparent)
(struct pdf-heading (level title page top) #:transparent)
(struct pdf-mark (name kind boxes text author color when reply-to) #:transparent)
(struct pdf-changed (sizes labels pages signatures) #:transparent)
(struct pdf-refused (change why) #:transparent)
(struct pdf-saved (bytes signatures old-content?))

(define-values (most-pages most-side most-letters most-links most-headings most-address most-title most-label most-marks most-text)
  (values 20000 200000 2000000 20000 50000 4000 500 100 20000 100000))

;; A list, no longer than that, of what `one` makes of each; #f where it makes #f of any.
(define (all-of v most one)
  (and (list? v) (<= (length v) most)
       (let loop ([v v] [made '()])
         (cond [(null? v) (reverse made)]
               [(one (car v)) => (lambda (x) (loop (cdr v) (cons x made)))]
               [else #f]))))
(define (ordinary? v) (and (real? v) (< -1e9 v 1e9)))

(define (answer->pages a)
  (define (side? v) (and (ordinary? v) (< 0 v most-side)))
  (define all (all-of (hash-ref a 'pages #f) most-pages (lambda (p) (and (list? p) (= (length p) 2) (andmap side? p) (cons (first p) (second p))))))
  (and all (pair? all) (vector->immutable-vector (list->vector all))))

(define (answer->opened a)
  (define sizes (answer->pages a))
  (define said (hash-ref a 'restricted '()))
  (define names (if (eq? said (json-null)) '() (all-of said 100 (lambda (v) (and (string? v) v)))))
  (define labels (if (none? (hash-ref a 'labels #f)) '() (labels-in (hash-ref a 'labels) (if sizes (vector-length sizes) 0))))
  (and sizes names labels
       (pdf-opened sizes (for/list ([known (in-list '(copy print annotate fill arrange))] #:when (member (symbol->string known) names)) known)
                   (and (pair? labels) (vector->immutable-vector (list->vector labels)))
                   (eq? (hash-ref a 'turns #f) #t)
                   (let ([can (hash-ref a 'changes '())]) (if (list? can) (for/list ([known (in-list '(highlight note))] #:when (member (symbol->string known) can)) known) '()))
                   (eq? (hash-ref a 'unrestrict #f) #t))))
(define (none? v) (or (not v) (eq? v (json-null))))
(define (labels-in v pages)
  (define all (all-of v most-pages (lambda (s) (and (string? s) (<= (string-length s) most-label) (string->immutable-string (string-normalize-spaces (without-marks s)))))))
  (and all (= (length all) pages) all))

(define (answer->words a rest)
  (define text (hash-ref a 'text #f))
  (define places (and (string? text) (<= (string-length text) most-letters) (= (bytes-length rest) (* 16 (string-length text))) (bytes->reals rest)))
  (and places (in-plain-letters text places)))

;; Many files give the shape that a letter takes beside others, U+FEE7 for an Arabic noon or U+FB01 for fi, and not the letters themselves. Nobody types those,
;; so they would not be found, and copying them gives other programs the same trouble.
(define shaped #rx"[\uFB00-\uFDFF\uFE70-\uFEFC]")
(define (plain c)                    ; an accent that stands alone comes with a space to carry it
  (if (regexp-match? shaped (string c)) (string-trim (string-normalize-nfkc (string c))) (string c)))
(define (plain-letters text)
  (if (regexp-match? shaped text) (string-append* (for/list ([c (in-string text)]) (plain c))) text))
;; Each letter that comes from one shape has a part of its box, the first at the right where they are written from there.
(define (in-plain-letters text places)
  (define new (plain-letters text))
  (cond
    [(or (eq? new text) (> (string-length new) most-letters)) (pdf-words (string->immutable-string text) places)]
    [else
     (define-values (made _end)
       (for/fold ([made (make-vector (* 4 (string-length new)) 0.0)] [at 0]) ([c (in-string text)] [i (in-naturals)])
         (define-values (left top right bottom) (apply values (for/list ([side 4]) (vector-ref places (+ (* 4 i) side)))))
         (define n (string-length (plain c)))
         (define wide (/ (- right left) (max n 1)))
         (for ([k (in-range n)])
           (define from (+ left (* wide (if (char>=? c #\uFB1D) (- n k 1) k))))
           (for ([v (in-list (list from top (+ from wide) bottom))] [side (in-naturals)]) (vector-set! made (+ (* 4 (+ at k)) side) v)))
         (values made (+ at n))))
     (pdf-words (string->immutable-string new) (vector->immutable-vector made))]))

;; A page and how far down it, or #f.
(define (place-in v pages)
  (define-values (page top) (values (hash-ref v 'page #f) (hash-ref v 'top #f)))
  (and (exact-nonnegative-integer? page) (< page pages) (list 'place page (and (ordinary? top) top))))

(define (answer->links a pages)
  (define (box v) (and (list? v) (= (length v) 4) (andmap ordinary? v) v))
  (all-of (hash-ref a 'links #f) most-links
          (lambda (v)
            (define boxes (and (hash? v) (all-of (hash-ref v 'boxes #f) 1000 box)))
            (define address (and boxes (hash-ref v 'address #f)))
            (and boxes
                 (pdf-link boxes (cond [(and (string? address) (<= (string-length address) most-address)) (list 'address (string->immutable-string address))]
                                       [else (or (place-in v pages) 'other)]))))))

;; A heading that leads nowhere is left out; the ones below it stay.
(define (answer->outline a pages)
  (define all
    (all-of (hash-ref a 'outline #f) most-headings
            (lambda (v)
              (define-values (level title) (if (hash? v) (values (hash-ref v 'level #f) (hash-ref v 'title #f)) (values #f #f)))
              (define place (and (exact-positive-integer? level) (string? title) (or (place-in v pages) 'nowhere)))
              (and place (if (pair? place) (pdf-heading (min level 50) (one-line title) (second place) (third place)) 'nowhere)))))
  (and all (filter pdf-heading? all)))
(define (without-marks s) (regexp-replace* #px"\\p{Cc}|\\p{Cf}" s " "))      ; what does not show, such as an end of a line
(define (one-line s)
  (define line (string-normalize-spaces (without-marks (substring s 0 (min most-title (string-length s))))))
  (if (string=? line "") "Untitled" line))

;; ---- changes ----------------------------------------------------------------------------------------

(define (box? v) (and (list? v) (= (length v) 4) (andmap ordinary? v)))
(define (color? v) (and (string? v) (regexp-match? #px"^#[0-9a-fA-F]{6}$" v)))
(define (time? v) (and (string? v) (regexp-match? #px"^\\d{4}-\\d\\d-\\d\\dT\\d\\d:\\d\\d:\\d\\dZ$" v)))
(define (short? v most) (and (string? v) (<= (string-length v) most)))
(define (written v) (and (string? v) (string->immutable-string v)))

(define (answer->marks a)
  (all-of (hash-ref a 'marks #f) most-marks
          (lambda (v)
            (define (its key [default #f]) (let ([it (hash-ref v key default)]) (if (none? it) default it)))
            (and (hash? v) (short? (its 'mark) most-label) (not (string=? (its 'mark) ""))
                 (short? (its 'text "") most-text) (short? (its 'author "") most-text)
                 (let ([boxes (all-of (its 'boxes) 1000 (lambda (b) (and (box? b) b)))])
                   (and boxes
                        (pdf-mark (written (its 'mark)) (or (for/first ([k (in-list '(highlight note underline strike))] #:when (equal? (its 'kind) (symbol->string k))) k) 'other)
                                  boxes (written (its 'text "")) (written (one-line* (its 'author ""))) (and (color? (its 'color)) (written (its 'color))) (and (time? (its 'when)) (written (its 'when)))
                                  (let ([to (its 'reply-to)]) (and (short? to most-label) (not (string=? to "")) (written to))))))))))
(define (one-line* s) (string-normalize-spaces (without-marks s)))

(define (signatures-in a) (for/first ([s (in-list '(none kept broken))] #:when (equal? (hash-ref a 'signatures "none") (symbol->string s))) s))
(define (answer->changed a)
  (define sizes (answer->pages a))
  (define labels (if (none? (hash-ref a 'labels #f)) '() (labels-in (hash-ref a 'labels) (if sizes (vector-length sizes) 0))))
  (define said (hash-ref a 'changed #f))
  (define pages (and sizes (not (none? said)) (all-of said most-pages (lambda (n) (and (exact-nonnegative-integer? n) (< n (vector-length sizes)) n)))))
  (define signatures (signatures-in a))
  (and sizes labels signatures (or pages (none? said))
       (pdf-changed sizes (and (pair? labels) (vector->immutable-vector (list->vector labels))) pages signatures)))
(define (answer->refused a)
  (define-values (n why) (values (hash-ref a 'change #f) (hash-ref a 'why #f)))
  (and (exact-nonnegative-integer? n) (pdf-refused n (and (short? why 100) (written why)))))
(define (answer->saved a rest)
  (define signatures (signatures-in a))
  (and signatures (regexp-match? #rx#"%PDF-" rest 0 (min 1024 (bytes-length rest)))
       (pdf-saved (bytes->immutable-bytes rest) signatures (eq? (hash-ref a 'old-content #f) #t))))

(define (answer->unrestricted a rest) (and (eq? (hash-ref a 'unrestricted #f) #t) (answer->saved a rest)))

(define (pdf-change? v)
  (define (name? s) (and (short? s most-label) (not (string=? s ""))))
  (match v
    [(list 'highlight name page boxes color text at author)
     (and (name? name) (exact-nonnegative-integer? page) (pair? boxes) (list? boxes) (andmap box? boxes) (color? color) (short? text most-text) (time? at) (or (not author) (short? author most-title)))]
    [(list 'note name page x y text at author)
     (and (name? name) (exact-nonnegative-integer? page) (ordinary? x) (ordinary? y) (short? text most-text) (time? at) (or (not author) (short? author most-title)))]
    [(list 'set-mark name text at) (and (name? name) (short? text most-text) (time? at))]
    [(list 'remove-mark name) (name? name)]
    [_ #f]))
(define (change->question c)
  (define (by author object) (if author (hash-set object 'author author) object))
  (match c
    [(list 'highlight name page boxes color text at author) (by author (hasheq 'do "highlight" 'mark name 'page page 'boxes boxes 'color color 'text text 'when at))]
    [(list 'note name page x y text at author) (by author (hasheq 'do "note" 'mark name 'page page 'x x 'y y 'text text 'when at))]
    [(list 'set-mark name text at) (hasheq 'do "set-mark" 'mark name 'text text 'when at)]
    [(list 'remove-mark name) (hasheq 'do "remove-mark" 'mark name)]))
