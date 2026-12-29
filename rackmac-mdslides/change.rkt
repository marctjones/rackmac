#lang racket/base
;; What a person does to the slides of a Markdown deck beside typing on them (docs/SLIDES.md, "Changing a slide"): new slides and copies, their order, a slide's layout and colors, the
;; deck's look, pictures and notes. Each gives the note as it is then, or raises exn:fail:user with words for the person.
;;
;; A note has no places on a slide, so there is a small choice of layouts. What Markdown has no words for is said in Marp's comments and in the words of a picture, which Marp shows as
;; Rackmac does and other programs leave alone.
;;
;; As in words.rkt a change is made in the text, and then the note is read again: it is only taken when the slides are those that were wanted.
(require racket/contract/base racket/list racket/match racket/string
         "../rackmac-slides/main.rkt" "main.rkt" "places.rkt" "words.rkt")
(define nat? exact-nonnegative-integer?)
(define shape/c (cons/c (or/c 'words 'block 'picture) (listof any/c)))
(provide
 (contract-out
  ;; Slides go by their place in the deck, from 0. The second value of these is where the caret goes.
  [with-slide-after (-> md-deck? (or/c #f nat?) (or/c 'text 'title 'two-columns) (values string? nat?))]
  [with-slide-copied (-> md-deck? nat? (values string? nat?))]
  [without-slide (-> md-deck? nat? (values string? nat?))]
  [with-slide-moved (-> md-deck? nat? nat? (values string? nat?))]
  [slide-start (-> md-deck? nat? nat?)]                       ; where its words start in the note
  ;; layouts that the note's convention has, and that of a slide
  [slide-layouts-of (-> md-deck? (listof symbol?))]
  [slide-layout-of (-> md-deck? nat? symbol?)]
  [with-slide-layout (-> md-deck? nat? symbol? string?)]
  ;; What Marp calls directives, of this slide alone: said is what stands there, or #f. with: another value, or none with #f.
  [slide-said (-> md-deck? nat? string? (or/c #f string?))]
  [with-slide-said (-> md-deck? nat? string? (or/c #f string?) string?)]
  [with-slide-class (-> md-deck? nat? string? boolean? string?)]
  [slide-class? (-> md-deck? nat? string? boolean?)]
  ;; A place for words, or for a picture, below what is on the slide: the note, and what is chosen there then, from and to.
  [with-room-for-words (-> md-deck? nat? (values string? nat? nat?))]
  [place-for-picture (-> md-deck? nat? nat?)]
  ;; A picture goes by its block and its place among the pictures of that. width: in pixels, as Marp has them.
  [picture-place (-> md-deck? nat? any/c nat? (or/c 'in-text 'left 'right 'behind))]
  [with-picture-place (-> md-deck? nat? any/c nat? (or/c 'in-text 'left 'right 'behind) string?)]
  [with-picture-width (-> md-deck? nat? any/c nat? exact-positive-integer? string?)]
  [without-picture (-> md-deck? nat? any/c nat? string?)]
  ;; Without the words, the table or the code that begins with this block, whose words were these.
  [without-shape (-> md-deck? nat? any/c string? string?)]
  [with-slide-notes (-> md-deck? nat? string? string? string?)]))

;; ---- what the note is made of -----------------------------------------------------------------------

(define (texts-of t) (for/list ([c (in-list (md-deck-slide-chunks t))]) (string-trim (substring (md-deck-text t) (md-chunk-start c) (md-chunk-end c)))))
(define (chunk-of t index)
  (or (slide-chunk t index)
      (refuse (if (and (zero? index) (title-slide-made? t)) "This slide is made of the title at the top of the note." "The slide has changed since. Try it again."))))
(define (offset t) (if (title-slide-made? t) 1 0))
(define (slide-start t index)
  (define c (slide-chunk t index))
  (cond [c (define m (regexp-match-positions #px"\\S" (md-deck-text t) (md-chunk-start c) (md-chunk-end c))) (if m (caar m) (md-chunk-start c))]
        [else 0]))
(define not-so "This cannot be done to the slides of this note. Change them in its text.")
;; The first of these notes that has just these slides.
(define (that-has wanted notes)
  (or (for/first ([make (in-list notes)] #:do [(define made (make)) (define again (and made (read-md-deck made)))] #:when (and again (equal? (texts-of again) wanted))) made)
      (refuse not-so)))
(define (insert-at xs i more) (let-values ([(a b) (split-at xs i)]) (append a more b)))
(define (trimmed-end text from to) (let on ([i to]) (if (and (> i from) (char-whitespace? (string-ref text (sub1 i)))) (on (sub1 i)) i)))

;; ---- slides -----------------------------------------------------------------------------------------

;; The note with a new slide after the chunk at i among its own, or before all with -1. With a line of its own between two slides where a heading does not begin one.
(define (put-after t i words)
  (define text (md-deck-text t))
  (define n (note-break text))
  (define all (md-deck-slide-chunks t))
  (define at (if (< i 0) (md-deck-head t) (let ([c (list-ref all i)]) (trimmed-end text (md-chunk-start c) (md-chunk-end c)))))
  (define before (substring text 0 at))
  (define after (substring text at))
  (define gap (if (or (string=? before "") (regexp-match? #rx"\n\r?\n$" before)) "" (if (regexp-match? #rx"\n$" before) n (string-append n n))))
  (define (rest-with rule?)
    (cond [(string=? (string-trim after) "") n]
          [rule? (string-append n n "---" n n (string-trim after #:right? #f))]
          [(regexp-match? #px"^[ \t]*\r?\n[ \t]*\r?\n" after) after]
          [else (string-append n n (string-trim after #:right? #f))]))
  (define ((made rule-before? rule-after?)) (string-append before gap (if rule-before? (string-append "---" n n) "") words (rest-with rule-after?)))
  (that-has (insert-at (texts-of t) (add1 i) (list (string-trim words)))
            (list (made #f #f) (made #t #f) (made #f #t) (made #t #t))))

(define (with-slide-after t index layout)
  (define n (note-break (md-deck-text t)))
  (define columns? (and (eq? layout 'two-columns) (memq layout (slide-layouts-of t))))
  (define said (and (eq? (md-deck-mode t) 'pandoc) (md-deck-slide-level t)))
  ;; where no heading has words below it yet, the level is 1 for want of a better one
  (define level (or (and said (or (> said 1) (regexp-match? #rx"(?m:^# )" (md-deck-text t))) said) (level-near t index) said 1))
  (define words
    (string-append (make-string level #\#) " " n n
                   (cond [columns? (columns-of (list "- " "- ") n)] [(eq? layout 'title) "<!-- _class: lead -->"] [else "- "])))
  (define i (if index (- index (offset t)) (- (length (md-deck-slide-chunks t)) 1)))
  (define made (put-after t i words))
  (define at (+ (slide-start (read-md-deck made) (+ i 1 (offset t))) level 1))
  (values made at))
;; Marp has headings of any level on its slides: a new one has that of its neighbour.
(define (level-near t index)
  (define c (and index (slide-chunk t index)))
  (define m (and c (regexp-match #px"(?m:^(#{1,6})[ \t])" (md-deck-text t) (md-chunk-start c) (md-chunk-end c))))
  (and m (string-length (second m))))
(define (columns-of bodies n)
  (string-append ":::: columns" n n (string-append* (for/list ([b (in-list bodies)]) (string-append "::: column" n n b n n ":::" n n))) "::::"))

(define (with-slide-copied t index)
  (define c (chunk-of t index))
  (define made (put-after t (- index (offset t)) (string-trim (substring (md-deck-text t) (md-chunk-start c) (md-chunk-end c)))))
  (values made (slide-start (read-md-deck made) (add1 index))))

(define (without-slide t index)
  (define c (chunk-of t index))
  (define text (md-deck-text t))
  (define i (- index (offset t)))
  (define texts (texts-of t))
  (define wanted (append (take texts i) (drop texts (add1 i))))
  (define end (+ (md-chunk-end c) (string-length (md-chunk-sep c))))
  (define before (if (zero? i) (md-chunk-start c) (md-chunk-end (list-ref (md-deck-slide-chunks t) (sub1 i)))))
  (define last? (= i (sub1 (length texts))))
  (define ((cut from to [more ""])) (text-spliced text (list (list from to more))))
  (define made
    (if (null? wanted)
        ((cut (md-chunk-start c) (md-chunk-end c)))
        (that-has wanted (append (if last? (list (cut (trimmed-end text 0 before) (md-chunk-end c) (note-break text))) '())
                                 (list (cut (md-chunk-start c) end) (cut before (md-chunk-end c))) (list (cut (md-chunk-start c) (md-chunk-end c)))))))
  (define again (read-md-deck made))
  (define left (+ (offset t) (length wanted)))
  (values made (if (zero? left) (string-length made) (slide-start again (min index (sub1 left))))))

(define (with-slide-moved t index to)
  (define c (chunk-of t index))
  (define k (offset t))
  (define all (md-deck-slide-chunks t))
  (define i (- index k))
  (define j (max 0 (min (sub1 (length all)) (- to k))))
  (cond
    [(= i j) (values (md-deck-text t) (slide-start t index))]
    [(md-deck-reorder-refusal t) => refuse]
    [else
     (define (moved xs) (define one (list-ref xs i)) (insert-at (append (take xs i) (drop xs (add1 i))) j (list one)))
     (define d (slides-view-deck (slides-lens-get md-slides-lens t)))
     (define slides (deck-slides d))
     (define made
       (that-has (moved (texts-of t))
                 (list (lambda () (md-deck-text (slides-lens-put md-slides-lens t (struct-copy deck d [slides (append (take slides k) (moved (drop slides k)))]))))
                       ;; where some slides begin with a heading and others after a line, taken out and put in again
                       (lambda ()
                         (define-values (without _at) (without-slide t index))
                         (put-after (read-md-deck without) (sub1 j) (list-ref (texts-of t) i))))))
     (values made (slide-start (read-md-deck made) (+ j k)))]))

;; ---- a change of one slide ----------------------------------------------------------------------------

;; The note with these edits, all of them in that slide. Every other slide stays as it is, and so do the words of this one but for those that ok? knows of.
(define (changed-slide t index edits [ok? (lambda (before after) (equal? before after))])
  (define c (chunk-of t index))
  (define made (text-spliced (md-deck-text t) edits))
  (define again (read-md-deck made))
  (define-values (was now) (values (texts-of t) (if again (texts-of again) '())))
  (define i (- index (offset t)))
  (define (words-of t c) (for/list ([l (in-list (slide-lines t c))]) (string-trim (line-words l))))
  (unless (and (= (length was) (length now))
               (for/and ([a (in-list was)] [b (in-list now)] [k (in-naturals)]) (or (= k i) (string=? a b)))
               (ok? (words-of t c) (words-of again (slide-chunk again index))))
    (refuse not-so))
  made)

;; The lines of a slide's text, each (list from to words), to being before its line break. code?: whether it is inside a block of code.
(define (text-lines t c)
  (define text (md-deck-text t))
  (define end (md-chunk-end c))
  (let on ([at (md-chunk-start c)] [fence #f])
    (cond
      [(>= at end) '()]
      [else
       (define break (or (for/first ([i (in-range at end)] #:when (char=? (string-ref text i) #\newline)) i) end))
       (define words (string-trim (substring text at break) "\r" #:left? #f))
       (define m (regexp-match #px"^\\s{0,3}(```+|~~~+)" words))
       (define inside (cond [(and fence m (string-prefix? (second m) fence)) #f] [fence fence] [m (second m)] [else #f]))
       (cons (list at (+ at (string-length words)) words (and (or fence m) #t)) (on (add1 break) inside))])))
(define (line-end text at)     ; after its line break
  (let on ([i at]) (cond [(>= i (string-length text)) i] [(char=? (string-ref text i) #\newline) (add1 i)] [else (on (add1 i))])))
(define (line-start text at) (let on ([i at]) (if (or (zero? i) (char=? (string-ref text (sub1 i)) #\newline)) i (on (sub1 i)))))
(define (blank-line? l) (string=? (string-trim (third l)) ""))
(define (directive-line? l)
  (define m (and (not (fourth l)) (regexp-match #px"^\\s*<!--(.*)-->\\s*$" (third l))))
  (and m (comment-directives (second m)) #t))
(define (fence-line l) (and (not (fourth l)) (regexp-match #px"^\\s*(:{3,})\\s*\\{?\\.?([A-Za-z-]*)\\}?\\s*$" (third l))))

;; The lines between the title, with what says how the slide looks, and the notes: what is on the slide.
(define (body-lines t c)
  (define all (text-lines t c))
  (define from (after-title t c all))
  (define rest (dropf (filter (lambda (l) (>= (first l) from)) all) (lambda (l) (or (blank-line? l) (directive-line? l)))))
  (define-values (body _)
    (splitf-at rest (lambda (l) (not (or (let ([m (fence-line l)]) (and m (equal? (third m) "notes")))
                                         (and (eq? (md-deck-mode t) 'marp) (not (fourth l)) (regexp-match? #rx"^ *<!--" (third l)) (not (directive-line? l))))))))
  (reverse (dropf (reverse body) blank-line?)))
;; Where the line after the title's begins, or the slide.
(define (after-title t c all)
  (define title (findf (lambda (l) (eq? (line-kind l) 'title)) (slide-lines t c)))
  (if title (line-end (md-deck-text t) (max (sub1 (line-last title)) (line-to title))) (first (or (findf (lambda (l) (not (blank-line? l))) all) (first all)))))

;; ---- how a slide looks --------------------------------------------------------------------------------

(define (said-comments t c)       ; (list from to alist) for each comment that says how the slide looks
  (define text (md-deck-text t))
  (for*/list ([m (in-list (regexp-match-positions* #px"<!--(.*?)-->" text (md-chunk-start c) (md-chunk-end c) #:match-select values))]
              [its (in-value (comment-directives (substring text (car (second m)) (cdr (second m)))))] #:when its)
    (list (caar m) (cdar m) its)))
(define (slide-said t index key)
  (define c (slide-chunk t index))
  (and c (for*/last ([s (in-list (said-comments t c))] [d (in-list (third s))] #:when (string=? (car d) (string-append "_" key))) (string-trim (cdr d) #px"[\"']"))))
(define (with-slide-said t index key value)
  (define c (chunk-of t index))
  (define text (md-deck-text t))
  (define n (note-break text))
  (define name (string-append "_" key))
  (define its (findf (lambda (s) (assoc name (third s))) (said-comments t c)))
  (define (written alist)
    (if (= (length alist) 1) (format "<!-- ~a: ~a -->" (car (first alist)) (cdr (first alist)))
        (string-append "<!--" n (string-append* (for/list ([d (in-list alist)]) (string-append (car d) ": " (cdr d) n))) "-->")))
  (define edits
    (cond
      [its
       (define left (for*/list ([d (in-list (third its))] [now (in-value (if (string=? (car d) name) (and value (cons name value)) d))] #:when now) now))
       (if (null? left) (list (without-block text (first its) (second its))) (list (list (first its) (second its) (written left))))]
      [value
       (define at (after-title t c (text-lines t c)))
       (define its-line (written (list (cons name value))))
       (list (list at at (cond [(= at (slide-start t index)) (string-append its-line n n)]
                               [(char=? (string-ref text (sub1 at)) #\newline) (string-append n its-line n)]
                               [else (string-append n n its-line n)])))]
      [else '()]))
  (changed-slide t index edits))
;; An edit that takes what is on lines of its own out, with the empty lines after it.
(define (without-block text from to)
  (define start (line-start text from))
  (define its-end (let on ([at (line-end text to)]) (let ([next (line-end text at)]) (if (and (> next at) (string=? (string-trim (substring text at next)) "")) (on next) at))))
  (cond [(string=? (string-trim (string-append (substring text start from) (substring text to (line-end text to)))) "") (list start its-end "")]
        [else (list from to "")]))

(define (classes t index) (string-split (or (slide-said t index "class") "")))
(define (slide-class? t index class) (and (member class (classes t index)) #t))
(define (with-slide-class t index class on?)
  (define now (let ([left (remove* (list class) (classes t index))]) (if on? (append left (list class)) left)))
  (with-slide-said t index "class" (if (null? now) #f (string-join now " "))))

;; ---- layouts ------------------------------------------------------------------------------------------

;; Marp has no columns.
(define (slide-layouts-of t) (if (eq? (md-deck-mode t) 'marp) '(text title) '(text title two-columns)))
(define (column-fences t c)      ; the lines that make columns, whichever they close
  (define-values (found _)
    (for/fold ([found '()] [open '()]) ([l (in-list (text-lines t c))])
      (define m (fence-line l))
      (cond [(not m) (values found open)]
            [(string=? (third m) "") (values (if (and (pair? open) (car open)) (cons l found) found) (if (pair? open) (cdr open) '()))]
            [else (define its? (and (member (third m) '("columns" "column")) #t)) (values (if its? (cons l found) found) (cons its? open))])))
  (reverse found))
(define (slide-layout-of t index)
  (define c (slide-chunk t index))
  (cond [(not c) 'title]
        [(and (eq? (md-deck-mode t) 'pandoc) (pair? (column-fences t c))) 'two-columns]
        [(slide-class? t index "lead") 'title]
        [else 'text]))
(define (with-slide-layout t index layout)
  (unless (memq layout (slide-layouts-of t)) (refuse "Marp has no columns. Put a picture at one side of the slide, or write \u201Cslides: true\u201D instead of \u201Cmarp: true\u201D at the top of the note."))
  (chunk-of t index)
  (define now (slide-layout-of t index))
  (define (again text) (read-md-deck text))
  (define plain
    (case now
      [(two-columns)
       (define text (md-deck-text t))
       (again (changed-slide t index (merged (for/list ([l (in-list (append (column-fences t (chunk-of t index)) (places-to-type t (chunk-of t index))))]) (without-block text (first l) (second l))))
                             ;; a column without words leaves none
                             (lambda (before after) (equal? (remove* '("") before) (remove* '("") after)))))]
      [(title) (again (with-slide-class t index "lead" #f))]
      [else t]))
  (cond
    [(eq? layout now) (md-deck-text t)]
    [(eq? layout 'text) (md-deck-text plain)]
    [(eq? layout 'title) (with-slide-class plain index "lead" #t)]
    [else (in-columns plain index)]))
(define (merged edits)
  (for/fold ([out '()] #:result (reverse out)) ([e (in-list (sort edits < #:key first))])
    (if (and (pair? out) (< (first e) (second (car out)))) (cons (list (first (car out)) (max (second e) (second (car out))) "") (cdr out)) (cons e out))))
;; The items without words that are all that their column has, but for one where no column has more.
(define (places-to-type t c)
  (define fences (column-fences t c))
  (define-values (columns _)
    (for/fold ([columns '()] [now #f]) ([l (in-list (text-lines t c))])
      (cond [(memf (lambda (f) (= (first f) (first l))) fences) (values (if (pair? now) (cons now columns) columns) '())]
            [(or (not now) (blank-line? l)) (values columns now)]
            [else (values columns (cons l now))])))
  (define empty (filter (lambda (ls) (and (null? (cdr ls)) (regexp-match? #px"^\\s*[-+*]\\s*$" (third (car ls))))) (reverse columns)))
  (map car (if (and (pair? empty) (= (length empty) (length columns))) (cdr empty) empty)))
;; What is on the slide goes in the left column. A picture that ends it goes in the right one.
(define (in-columns t index)
  (define c (chunk-of t index))
  (define text (md-deck-text t))
  (define n (note-break text))
  (define body (body-lines t c))
  (define (part from to) (string-trim (substring text from to) #px"[ \t]*\r?\n" #:repeat? #t))
  (cond
    [(null? body)
     (define all (text-lines t c))
     (define at (let ([its (last (cons #f (filter (lambda (l) (or (directive-line? l) (and (not (blank-line? l)) (< (first l) (after-title t c all))))) all)))]) (if its (second its) (md-chunk-start c))))
     (changed-slide t index (list (list at at (string-append n n (columns-of (list "- " "- ") n))))
                    (lambda (before after) (equal? before (remove* '("") after))))]
    [else
     (define-values (from to) (values (first (first body)) (second (last body))))
     (define photo (for/last ([p (in-list (slide-photos t c))] #:when (and (photo-alone? p) (> (photo-outer p) from) (>= (photo-last p) (- to 2)) (eq? (picture-place-of text p) 'in-text))) p))
     (define bodies (if photo (list (part from (photo-outer photo)) (part (photo-outer photo) to)) (list (part from to) "- ")))
     (changed-slide t index (list (list from to (columns-of bodies n))) (lambda (before after) (equal? (remove* '("") before) (remove* '("") after))))]))

;; ---- more on a slide ------------------------------------------------------------------------------------

(define (end-of-body t index)
  (define c (chunk-of t index))
  (when (eq? (slide-layout-of t index) 'two-columns) (refuse "Put it in one of the two columns: click there first."))
  (define all (text-lines t c))
  (define body (body-lines t c))
  (define title-end (after-title t c all))
  (define above (filter (lambda (l) (and (not (blank-line? l)) (or (< (first l) title-end) (directive-line? l)))) all))
  (cond [(pair? body) (second (last body))] [(pair? above) (second (last above))] [else (md-chunk-start c)]))
(define (place-for-picture t index) (end-of-body t index))
;; An item without words, which shows as a place to type in; below a large title there are none, so there a word to type over.
(define (with-room-for-words t index)
  (define at (end-of-body t index))
  (define n (note-break (md-deck-text t)))
  (define title? (eq? (slide-layout-of t index) 'title))
  (define words (if title? "Subtitle" "- "))
  (define items? (let ([ls (body-lines t (chunk-of t index))]) (and (pair? ls) (regexp-match? #px"^\\s*([-+*]|[0-9]+[.)])\\s" (third (last ls))))))
  (define its (string-append (if (and items? (not title?)) n (string-append n n)) words))
  (define made (changed-slide t index (list (list at at its)) (lambda (before after) (equal? before (remove* (list (if title? "Subtitle" "")) after)))))
  (define end (+ at (string-length its)))
  (values made (if title? (- end (string-length words)) end) end))

;; ---- pictures -------------------------------------------------------------------------------------------

(define (picture-of t index id n)
  (define all (filter (lambda (p) (equal? (photo-id p) id)) (slide-photos t (chunk-of t index))))
  (if (< n (length all)) (list-ref all n) (refuse "Choose a picture on the slide first.")))
(define (words-of-picture text p) (substring text (photo-text-from p) (photo-text-to p)))
(define (has? words name) (regexp-match? (pregexp (format "(?:^|\\s)~a(?::[^\\s]*)?(?=\\s|$)" name)) words))
(define (without words names)
  (string-join (filter (lambda (w) (not (regexp-match? (pregexp (format "^(?:~a)(?::.*)?$" (string-join names "|"))) w))) (string-split words)) " "))
(define (picture-place-of text p)
  (define words (words-of-picture text p))
  (cond [(not (has? words "bg")) 'in-text] [(has? words "left") 'left] [(has? words "right") 'right] [else 'behind]))
(define (picture-place t index id n) (picture-place-of (md-deck-text t) (picture-of t index id n)))
(define (with-picture-words t index p words) (changed-slide t index (list (list (photo-text-from p) (photo-text-to p) words))))
(define (with-picture-place t index id n place)
  (define p (picture-of t index id n))
  (define text (md-deck-text t))
  (unless (or (photo-alone? p) (eq? place 'in-text)) (refuse "This picture stands among words. Put it in a paragraph of its own in the note's text first."))
  (when (and (memq place '(left right)) (eq? (slide-layout-of t index) 'two-columns)) (refuse "This slide has two columns. Choose another layout for it first."))
  (define now (words-of-picture text p))
  (define plain (without now (if (eq? (picture-place-of text p) place) '() '("bg" "left" "right" "fit" "contain" "cover" "auto"))))
  (cond
    [(eq? (picture-place-of text p) place) text]
    ;; a background has the size of its place
    [else (define how (case place [(left) "bg left"] [(right) "bg right"] [(behind) "bg"] [else #f]))
          (define its (if how (without plain '("w" "h" "width" "height")) plain))
          (with-picture-words t index p (string-trim (if how (string-append how " " its) its)))]))
(define (with-picture-width t index id n width)
  (define p (picture-of t index id n))
  (define text (md-deck-text t))
  (unless (eq? (picture-place-of text p) 'in-text) (refuse "This picture fills its side of the slide. Put it in the text to make it another size."))
  (with-picture-words t index p (string-trim (format "w:~a ~a" width (without (words-of-picture text p) '("w" "h" "width" "height"))))))
(define (without-picture t index id n)
  (define p (picture-of t index id n))
  (define text (md-deck-text t))
  (changed-slide t index (list (if (photo-alone? p) (without-block text (photo-outer p) (photo-last p)) (list (photo-from p) (photo-to p) "")))))

(define (without-shape t index id shown)
  (define c (chunk-of t index))
  (define text (md-deck-text t))
  (define all (slide-lines t c))
  (define its
    (let ([from (or (member id all (lambda (id l) (equal? id (line-id l)))) (refuse "The slide has changed since. Try it again."))])
      (case (line-kind (first from))
        [(cell) (takef from (lambda (l) (eq? (line-kind l) 'cell)))]
        [(code) (takef from (lambda (l) (equal? (line-id l) id)))]
        [else (or (shape-lines all id shown) (refuse "The slide has changed since. Try it again."))])))
  (define left (remq* its all))
  (define last-l (last its))
  (define-values (from to)
    (case (line-kind last-l)
      [(cell) (values (line-start text (line-from (first its))) (trimmed-end text 0 (line-end text (line-to last-l))))]     ; with its rows' marks
      [(code) (values (line-outer (first its)) (trimmed-end text 0 (line-last last-l)))]
      [else (values (line-outer (first its)) (line-to last-l))]))
  (changed-slide t index (list (without-block text from to))
                 (lambda (_before after) (equal? after (map (lambda (l) (string-trim (line-words l))) left)))))

;; ---- notes ----------------------------------------------------------------------------------------------

(define (with-slide-notes t index shown wanted)
  (define c (chunk-of t index))
  (define its (filter (lambda (l) (eq? (line-region l) 'notes)) (slide-lines t c)))
  (define marp? (eq? (md-deck-mode t) 'marp))
  (define text (md-deck-text t))
  (define n (note-break text))
  (define said? (ormap (lambda (l) (not (string=? (string-trim (line-words l)) ""))) its))
  (cond
    [(and said? (string=? (string-trim wanted) ""))
     (define body (map (lambda (l) (string-trim (line-words l))) (filter (lambda (l) (not (eq? (line-region l) 'notes))) (slide-lines t c))))
     (define edits
       (if marp?
           (remove-duplicates (for/list ([l (in-list its)]) (without-block text (line-outer l) (line-last l))))
           (notes-blocks t c)))
     (changed-slide t index edits (lambda (_before after) (equal? after body)))]
    [said? (with-shape-words t index (line-id (first its)) shown wanted)]
    [(string=? (string-trim wanted) "") text]
    [else
     (define at (trimmed-end text (md-chunk-start c) (md-chunk-end c)))
     ;; the words are put in as any others are, so that a sign in them is a letter
     (define made (text-spliced text (append (if marp? '() (notes-blocks t c)) (list (list at at (string-append n n (if marp? "<!-- Notes -->" (string-append "::: notes" n n "Notes" n n ":::"))))))))
     (define again (or (read-md-deck made) (refuse not-so)))
     (define new (findf (lambda (l) (and (eq? (line-region l) 'notes) (string=? (string-trim (line-words l)) "Notes"))) (slide-lines again (chunk-of again index))))
     (unless new (refuse not-so))
     (with-shape-words again index (line-id new) "Notes" (string-trim wanted))]))
(define (notes-blocks t c)
  (define text (md-deck-text t))
  (let on ([ls (text-lines t c)])
    (define from (memf (lambda (l) (let ([m (fence-line l)]) (and m (equal? (third m) "notes")))) ls))
    (define end (and from (findf (lambda (l) (let ([m (fence-line l)]) (and m (string=? (third m) "")))) (cdr from))))
    (cond [end (cons (without-block text (first (car from)) (second end)) (on (cdr (memq end ls))))] [else '()])))
