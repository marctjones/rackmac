#lang racket/base
;; Things of one drawing put into another, or once more into the same, looking as they did. Pure. For edit.rkt, whose contracts say what others may use.
(require racket/list racket/match racket/string (only-in "drawing.rkt" drawing-height drawing-width) "arrange.rkt" "changes.rkt" "source.rkt" "style.rkt" "things.rkt" "tree.rkt" "values.rkt")
(provide things-with-pasted things-alone)

;; ---- as a drawing of their own ----------------------------------------------------------------------

;; The file with only these to be seen, and as large as they are: for a picture of them.
(define (things-alone v places)
  (define its (own-places places))
  (define tag (string->bytes/latin-1 (string-append (prefix-of v) "defs")))
  (define boxes (filter values (map (lambda (p) (thing-box v p)) its)))
  (define (related? p) (ormap (lambda (q) (or (equal? p q) (inside? p q) (inside? q p))) its))
  (cond
    [(null? boxes) gone]
    [else
     (define others (own-places (for/list ([p (in-list (things-parts v))] #:unless (related? (part-place p))) (part-place p))))
     (define alone
       (with-changes (things-bytes v)
         (append* (for/list ([p (in-list others)]) (let ([s (spot-of v p)]) (list (list (spot-from s) (spot-from s) (bytes-append #"<" tag #">")) (list (spot-to s) (spot-to s) (bytes-append #"</" tag #">"))))))))
     (define its-things (read-things alone))
     (if its-things (page-changed its-things (around boxes) (root-back v)) gone)]))

;; ---- into another -----------------------------------------------------------------------------------

(define (encoding-of bs)
  (match (regexp-match #px#"^\\s*<[?]xml[^>]*encoding\\s*=\\s*[\"']([-A-Za-z0-9_.]+)" bs) [(list _ its) (string-downcase (bytes->string/latin-1 its))] [_ "utf-8"]))
(define id-rx #px#"(\\sid\\s*=\\s*[\"'])([^\"']*)")
(define use-rx #px#"(#)([^\"'()&\\s]+)")
(define held-rx #px#"(\\sdata-(?:from|to)\\s*=\\s*[\"'])([^\"']*)")
(define (ids-in rx bs) (remove-duplicates (regexp-match* rx bs #:match-select third)))
(define (spots-under s) (cons s (append-map spots-under (spot-kids s))))

;; source, places: what was copied, and out of which file. -> the file, and the places of the new ones, which are on top. They stand where they stood, but beside what is
;; there already, and in the middle where that would be outside of the drawing.
(define most-pasted 3000)      ; each takes a search through the names in the file, and 3,000 took two seconds
(define (things-with-pasted v source places)
  (define its (filter (lambda (p) (named source p)) (own-places places)))
  (define bs (things-bytes source))
  (define (bytes-of s) (subbytes bs (spot-from s) (spot-to s)))
  (define-values (raws spots) (values (map (lambda (p) (bytes-of (spot-of source p))) its) (map (lambda (p) (spot-of source p)) its)))
  (define same? (equal? bs (things-bytes v)))
  (define-values (from-ids to-ids) (values (ids-of source) (ids-of v)))
  (cond
    [(null? its) (values "What was copied is not there any more." '())]
    [(> (length its) most-pasted) (values (format "These are ~a things. Rackmac pastes up to ~a at once. Make a group of them first, or choose fewer." (length its) most-pasted) '())]
    [(not (andmap (lambda (p) (movable? (named source p))) its)) (values no-move '())]
    [(not (equal? (prefix-of v) (prefix-of source))) (values "The other drawing is written in another way, and Rackmac cannot paste from it." '())]
    [(ormap (lambda (raw) (or (regexp-match? #px#"&(?!#|amp;|lt;|gt;|quot;|apos;)" raw) (and (regexp-match? #rx#"[\200-\377]" raw) (not (equal? (encoding-of bs) (encoding-of (things-bytes v))))))) raws)
     (values "This has letters in it that the other drawing writes in another way, and Rackmac cannot paste it." '())]
    [else
     ;; what they are drawn with, such as a gradient, unless the file has just that already
     (define own-ids (append-map (lambda (r) (ids-in id-rx r)) raws))
     (define needed
       (let more ([look (append-map (lambda (r) (ids-in use-rx r)) raws)] [known own-ids] [out '()])
         (cond
           [(null? look) (reverse out)]
           [(or (member (car look) known) (not (hash-ref from-ids (car look) #f))) (more (cdr look) known out)]
           [else
            (define raw (bytes-of (hash-ref from-ids (car look))))
            (define there (hash-ref to-ids (car look) #f))
            (define has-it? (and there (equal? raw (subbytes (things-bytes v) (spot-from there) (spot-to there)))))
            (more (append (cdr look) (ids-in use-rx raw)) (cons (car look) (append (if has-it? '() (ids-in id-rx raw)) known)) (if has-it? out (cons raw out)))])))
     (define coming (append own-ids (append-map (lambda (r) (ids-in id-rx r)) needed)))
     (define renamed
       (for/fold ([names (hash)]) ([id (in-list (remove-duplicates coming))] #:when (hash-ref to-ids id #f))
         (define base (regexp-replace #px#"-[0-9]{1,6}$" id #""))
         (define new (for/first ([n (in-naturals 2)] #:unless (let ([try (name-of base n)]) (or (hash-ref to-ids try #f) (member try coming) (member try (hash-values names))))) (name-of base n)))
         (hash-set names id new)))
     (define (own raw)
       (define (other rx bs) (regexp-replace* rx bs (lambda (_ before id) (bytes-append before (hash-ref renamed id id)))))
       (define held (regexp-replace* #px#"\\sdata-(?:from|to)\\s*=\\s*(?:\"([^\"]*)\"|'([^']*)')" raw (lambda (all a b) (if (member (or a b) own-ids) all #""))))
       (other held-rx (other use-rx (other id-rx held))))
     (define declared (lambda (prefix) (or (equal? prefix "xml") (raw (things-root v) (string-append "xmlns:" prefix)))))
     (define pieces (map (lambda (s) (own (known-names source s declared))) spots))
     (define its-defs (map (lambda (r) (own r)) needed))
     (define count (length (spot-kids (things-root v))))
     (define-values (dx dy) (beside v source its same?))
     (define tag (string->bytes/latin-1 (string-append (prefix-of v) "defs")))
     (define all (append (if (null? its-defs) '() (list (apply bytes-append (append (list #"<" tag #">") its-defs (list #"</" tag #">"))))) pieces))
     (define first-one (+ count (if (null? its-defs) 0 1)))
     (define new-places (for/list ([_ (in-list its)] [i (in-naturals first-one)]) (list i)))
     (define put-in (with-changes (things-bytes v) (put-in-changes v (apply bytes-append (add-between all #"\n")))))
     (define placed (as-before put-in source its new-places renamed dx dy))
     (define done (and placed (settled placed)))
     (if (and done (as-large? (read-things done) new-places source its)) (values done new-places) (values "Rackmac cannot paste this into the drawing, since its size depends on what it stood in." '()))]))
;; A size that is said as a part of what holds it is another one elsewhere.
(define (as-large? v places source its)
  (define (size v p) (match (thing-box v p) [(list l t r b) (list (- r l) (- b t))] [_ '(0 0)]))
  (and v (for/and ([p (in-list its)] [q (in-list places)])
           (define-values (old new) (values (size source p) (size v q)))
           (define most (max 1e-6 (apply max old)))
           (andmap (lambda (a b) (<= (abs (- a b)) (* 0.05 most))) old new))))
(define (name-of base n) (bytes-append base #"-" (string->bytes/latin-1 (number->string n))))
(define (ids-of v) (for*/hash ([s (in-list (spots-under (things-root v)))] [id (in-value (raw s "id"))] #:when id) (values (string->bytes/latin-1 id) s)))

;; An element without what the other file has no name for.
(define (known-names source s declared)
  (define from (spot-from s))
  (define changes
    (for*/list ([k (in-list (spots-under s))] [a (in-list (spot-attrs k))]
                [m (in-value (regexp-match #rx"^([^:]+):(.+)$" (first a)))]
                #:when (and m (not (equal? (second m) "xmlns")) (not (declared (second m)))))
      ;; the plain one is stronger, and there may not be two
      (if (and (equal? (first a) "xlink:href") (not (assoc "href" (spot-attrs k))))
          (list (- (second a) from) (- (+ (second a) (string-length "xlink:href")) from) #"href")
          (list (- (sub1 (second a)) from) (- (third a) from) #""))))
  (with-changes (subbytes (things-bytes source) from (spot-to s)) changes))

(define (beside v source its same?)
  (define d (things-drawing v))
  (define box (around (or (let ([all (filter values (map (lambda (p) (thing-box source p)) its))]) (and (pair? all) all)) '((0.0 0.0 0.0 0.0)))))
  (match-define (cons x y) (box-middle box))
  (define-values (nx ny)
    (if (and (<= 0 x (drawing-width d)) (<= 0 y (drawing-height d))) (free-place v x y) (free-place v (/ (drawing-width d) 2) (/ (drawing-height d) 2))))
  ;; a line's middle can be free though it is the same drawing
  (if (and same? (= nx x) (= ny y)) (let ([step (* 0.05 (drawing-least v))]) (values step step)) (values (- nx x) (- ny y))))

;; The things where they are to stand, and each part of them with the look that it had: what it got from the groups it was in, or from the other file's rules, is written into
;; it. From the outside in, since a part hands its look on.
(define (as-before bs source its places renamed dx dy)
  (define v (read-things bs))
  (define moved
    (and v (andmap (lambda (q) (named v q)) places)
         (with-changes bs
           (append* (for/list ([p (in-list its)] [q (in-list places)])
                      (define-values (old new) (values (named source p) (named v q)))
                      (define back (matrix-inverse (part-matrix new)))
                      (define own (matrix-times back (matrix-times (shift dx dy) (matrix-times (part-matrix old) (part-own old)))))
                      (define write (number-writer v (matrix-growth (part-matrix new))))
                      (cond [(near-matrix? (part-matrix old) (part-matrix new))
                             (define-values (x0 y0) (matrix-at back 0.0 0.0))
                             (define-values (x1 y1) (matrix-at back dx dy))
                             (moving (spot-of v q) (- x1 x0) (- y1 y0) write)]
                            [else (value-change (spot-of v q) "transform" (matrix-words write own))]))))))
  (define (renamed-in value)
    (bytes->string/latin-1 (regexp-replace* use-rx (string->bytes/latin-1 value (char->integer #\?)) (lambda (_ before id) (bytes-append before (hash-ref renamed id id))))))
  (let again ([bs moved] [more 60])
    (define v (and bs (read-things bs)))
    (define-values (changes _done)
      (for*/fold ([changes '()] [done '()] #:result (values changes done))
                 ([(p q) (in-parallel (if v its '()) (if v places '()))]
                  [old (in-list (sort (filter (lambda (o) (or (equal? (part-place o) p) (inside? (part-place o) p))) (things-parts source)) place<? #:key part-place))])
        (define place (append q (drop (part-place old) (length p))))
        (define new (named v place))
        (define lost
          (if (or (not new) (ormap (lambda (d) (inside? place d)) done))
              '()
              (for*/list ([(k value) (in-hash (part-style old))] #:unless (eq? k 'transform)
                          [value (in-value (renamed-in value))]
                          #:unless (equal? value (style-ref (part-style new) k)))
                (color-changes (spot-of v place) k value (or (hash-ref (part-ruled new) k #f) (and (memq k in-styles) #t))))))
        (if (null? lost) (values changes done) (values (cons (cons place lost) changes) (cons place done)))))
    (cond [(or (not v) (null? changes) (= more 0)) bs]
          ;; one property of each at a time, since two may stand in the same style
          [else (again (with-changes bs (append* (map second changes))) (sub1 more))])))
(define (near-matrix? a b) (for/and ([x (in-vector a)] [y (in-vector b)]) (< (abs (- x y)) 1e-9)))
