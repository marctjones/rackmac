#lang racket/base
;; For an editor of a Markdown deck's slides (docs/SLIDES.md, "Changing a slide"): each change as edits of the note's text, by where the caret or the selection is in it, and where what
;; is chosen on a slide is in the note. The changes themselves are in words.rkt and change.rkt.
;;
;; A source is what a shape on a slide is made of, as made-pptx has it (pptx.rkt), and (list 'cell id) for a cell of a table.
(require racket/contract/base racket/list racket/match racket/string
         (only-in "../rackmac-markdown/main.rkt" front-matter-field) "main.rkt" "change.rkt" "places.rkt" "pptx.rkt" "words.rkt")
(define nat? exact-nonnegative-integer?)
(define source/c (cons/c (or/c 'words 'code 'cell 'table 'picture) list?))
(provide
 (contract-out
  ;; What the slide with these places in the note is like, or #f for a note that is no deck. index: its place from 0. picture: how the picture lies that is chosen, or that is
  ;; behind or beside its words, 'in-text, 'left, 'right or 'behind; #f without one. made?: whether the top of the note makes it. color: as "#rrggbb" or #f.
  [struct deck-facts ([index nat?] [count nat?] [made? boolean?] [layout (or/c #f symbol?)] [layouts (listof symbol?)] [picture (or/c #f 'in-text 'left 'right 'behind)]
                      [color (or/c #f string?)] [dark? boolean?] [theme string?] [numbers? boolean?] [footer string?])]
  [deck-facts-at (->* (string? nat?) (nat?) (or/c #f deck-facts?))]
  ;; What becomes of the note: the edit, and what is selected then, or #f to leave that. Or a sentence that says why not.
  ;; from, to: what is selected now. The changes are those of `match` below.
  [deck-changed (->* (string? nat? nat? symbol?) () #:rest list? (or/c string? (list/c (list/c nat? nat? string?) (or/c #f (cons/c nat? nat?)))))]
  ;; What is selected in the words shown of a shape, in the note; without words the whole of what is there. #f when the slide says something else now.
  [deck-place (->* (string? nat? source/c) ((or/c #f string?) nat? nat?) (or/c #f (cons/c nat? nat?)))]
  [place-for-new-picture (-> string? nat? (or/c string? nat?))]))      ; or why there is none

(struct deck-facts (index count made? layout layouts picture color dark? theme numbers? footer) #:transparent)

(define (slide-count t) (+ (length (md-deck-slide-chunks t)) (if (title-slide-made? t) 1 0)))
(define (index-at t place)
  (define before (for/sum ([c (in-list (md-deck-slide-chunks t))] #:when (<= (md-chunk-start c) place)) 1))
  (max 0 (if (title-slide-made? t) before (sub1 before))))
;; The picture that is chosen, else the one behind or beside the words, as its block and its place in that; or #f.
(define (picture-at t index from to)
  (define c (slide-chunk t index))
  (define all (if c (slide-photos t c) '()))
  (define (nth-of p) (list (photo-id p) (index-of (filter (lambda (o) (equal? (photo-id o) (photo-id p))) all) p eq?)))
  (define p (or (findf (lambda (p) (and (<= (photo-from p) from) (<= to (photo-to p)) (< from (photo-to p)))) all)
                (findf (lambda (p) (not (eq? (apply picture-place t index (nth-of p)) 'in-text))) all)))
  (and p (nth-of p)))

(define (deck-facts-at text from [to from])
  (define t (read-md-deck text))
  (and t
       (let* ([index (index-at t from)] [there? (< index (slide-count t))] [made? (not (slide-chunk t index))] [p (picture-at t index from to)])
         (define (field name) (or (front-matter-field text name) ""))
         (deck-facts index (slide-count t) (and there? made?) (and there? (slide-layout-of t index)) (if made? '() (slide-layouts-of t)) (and p (apply picture-place t index p))
                     (let ([its (css-color (slide-said t index "backgroundColor"))]) (and its (string-append "#" (string-downcase its)))) (slide-class? t index "invert")
                     (let ([its (field "theme")]) (if (member its '("gaia" "uncover")) its "default")) (string=? (string-downcase (field "paginate")) "true") (field "footer")))))

(define (deck-changed text from to what . arguments)
  (define t (read-md-deck text))
  (with-handlers ([exn:fail:user? exn-message])
    (unless t (refuse "This note has no slides."))
    (define index (index-at t from))
    (define (there) (if (zero? (slide-count t)) (refuse "This note has no slides yet.") index))
    (define (as-edit made [select #f]) (list (difference text made) select))
    (define-syntax-rule (going e) (let-values ([(made at) e]) (as-edit made (cons at at))))
    (define (picture) (or (picture-at t (there) from to) (refuse "Choose a picture on the slide first.")))
    ;; the picture is chosen after it too
    (define (with-picture-chosen made its)
      (define again (read-md-deck made))
      (define all (slide-photos again (slide-chunk again index)))
      (define its-dest (let ([p (list-ref (filter (lambda (p) (equal? (photo-id p) (first its))) (slide-photos t (slide-chunk t index))) (second its))]) (photo-dest p)))
      (define n (index-of (map photo-dest all) its-dest))
      (as-edit made (and n (let ([p (list-ref all n)]) (cons (photo-from p) (photo-to p))))))
    (match (cons what arguments)
      [(list 'new layout) (going (with-slide-after t (and (positive? (slide-count t)) index) (or layout (if (eq? (slide-layout-of t index) 'two-columns) 'two-columns 'text))))]
      [(list 'copy) (going (with-slide-copied t (there)))]
      [(list 'delete) (going (without-slide t (there)))]
      [(list 'move-by by) (going (with-slide-moved t (there) (max 0 (min (sub1 (slide-count t)) (+ index by)))))]
      [(list 'move at to) (going (with-slide-moved t at to))]
      [(list 'layout layout) (as-edit (with-slide-layout t (there) layout))]
      [(list 'color color)
       (define made (with-slide-said t (there) "backgroundColor" color))
       (define again (read-md-deck made))
       ;; words that can be read on it
       (as-edit (cond [(and color (dark? color)) (with-slide-said again index "color" light-words)]
                      [(equal? (slide-said again index "color") light-words) (with-slide-said again index "color" #f)]
                      [else made]))]
      [(list 'dark on?) (as-edit (with-slide-class t (there) "invert" on?))]
      [(list 'theme name) (as-edit (with-field text "theme" name))]
      [(list 'numbers on?) ;; a word of YAML's own, which it is not between quotation marks
       (define word (if on? "true" "false"))
       (as-edit (regexp-replace #px"(?m:^paginate: \"(?:true|false)\")" (with-field text "paginate" word) (string-append "paginate: " word)))]
      [(list 'footer words) (as-edit (with-field text "footer" words))]
      [(list 'picture-place place) (define its (picture)) (with-picture-chosen (apply with-picture-place t index (append its (list place))) its)]
      [(list 'picture-width width) (define its (picture)) (with-picture-chosen (apply with-picture-width t index (append its (list width))) its)]
      [(list 'room-for-words) (let-values ([(made from to) (with-room-for-words t (there))]) (as-edit made (cons from to)))]
      [(list 'notes at shown wanted) (as-edit (with-slide-notes t at shown wanted))]
      [(list 'words at source shown wanted) (as-edit (with-shape-words t at (second source) shown wanted))]
      [(list 'delete-shape at (list 'picture id n) _) (as-edit (without-picture t at id n))]
      [(list 'delete-shape at (list 'table (list (list id _ ...) _ ...)) _) (as-edit (without-shape t at id ""))]
      [(list 'delete-shape at (list _ (? exact-integer? id)) shown) (as-edit (without-shape t at id shown))]
      [_ (refuse "The top of the note says this. Change it there.")])))
(define light-words "#ffffff")
(define (dark? color)
  (define its (css-color color))
  (define (part i) (string->number (substring its i (+ i 2)) 16))
  (and its (< (+ (* 0.299 (part 0)) (* 0.587 (part 2)) (* 0.114 (part 4))) 128)))

;; The one stretch in which they differ.
(define (difference old new)
  (define-values (n m) (values (string-length old) (string-length new)))
  (define from (let on ([i 0]) (if (and (< i n) (< i m) (char=? (string-ref old i) (string-ref new i))) (on (add1 i)) i)))
  (define after (let on ([i 0]) (if (and (< i (- (min n m) from)) (char=? (string-ref old (- n i 1)) (string-ref new (- m i 1)))) (on (add1 i)) i)))
  (list from (- n after) (substring new from (- m after))))

(define (deck-place text index source [shown #f] [from 0] [to from])
  (define t (read-md-deck text))
  (define c (and t (slide-chunk t index)))
  (define ls (if c (slide-lines t c) '()))
  (define (line-of id) (findf (lambda (l) (equal? (line-id l) id)) ls))
  (match source
    [(list 'picture id n)
     (define all (if c (filter (lambda (p) (equal? (photo-id p) id)) (slide-photos t c)) '()))
     (and (< n (length all)) (let ([p (list-ref all n)]) (cons (photo-from p) (photo-to p))))]
    [(list 'table (list (list id _ ...) _ ...)) (define l (line-of id)) (and l (cons (line-from l) (line-from l)))]
    [(list _ (? exact-integer? id))
     (cond [shown (define its (shape-lines ls id shown)) (and its (shape-place its shown from to))]
           [else (define l (line-of id)) (and l (cons (line-from l) (line-from l)))])]
    [_ #f]))

(define (place-for-new-picture text at)
  (define t (read-md-deck text))
  (with-handlers ([exn:fail:user? exn-message])
    (when (or (not t) (zero? (slide-count t))) (refuse "This note has no slides yet."))
    (place-for-picture t (index-at t at))))
