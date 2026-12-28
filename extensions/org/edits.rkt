#lang rackmac/part
;; What the commands do to an Org text. Each gives the changes to make, as a list of (list from to new) in the order of the text
;; and with places in the text as it was, or those in a `moved`, or #f when it does not apply. A change covers no more than it has to.
(require racket/list racket/string "parser.rkt")
(provide (struct-out moved) heading-at state-at set-state next-state set-priority priority-at set-tags tags-at move-heading-down move-heading-up
         demote-heading promote-heading set-heading-level toggle-mark apply-changes headings-of nodes-of at-place? path-to blank-from line-start words-end newline-at)

(define (apply-changes s changes)
  (define-values (parts at)
    (for/fold ([parts '()] [at 0]) ([c (in-list changes)])
      (values (list* (caddr c) (substring s at (car c)) parts) (cadr c))))
  (apply string-append (reverse (cons (substring s at) parts))))

(define (nodes-of n type)
  (append (if (eq? (node-type n) type) (list n) '()) (append* (for/list ([c (in-list (node-children n))]) (nodes-of c type)))))
(define (headings-of d) (nodes-of (org-text-tree d) 'headline))
(define (at-place? n place) (and (<= (node-begin n) place) (< place (node-end n))))
(define (blank-from s i) (if (and (< i (string-length s)) (memv (string-ref s i) '(#\space #\tab))) (blank-from s (add1 i)) i))
;; The headings around `place`, the outermost first.
(define (path-to tree place) (append* (for/list ([h (in-list (node-children tree))] #:when (and (eq? (node-type h) 'headline) (at-place? h place))) (cons h (path-to h place)))))

(define (heading-at d place)
  (define path (path-to (org-text-tree d) place))
  (and (pair? path) (last path)))

;; ------------------------------------------------------------------------------------------------ states

;; The heading around `place` gets the state `word`, or none for #f.
(define (set-state d place word)
  (define path (path-to (org-text-tree d) place))
  (and (pair? path)
       (let* ([s (org-text-text d)] [h (last path)] [stars (+ (node-begin h) (car (node-facts h)))] [old (cadr (node-facts h))] [i (blank-from s stars)])
         (cond [(equal? old word) '()]
               [(and old word) (list (list i (+ i (string-length old)) word))]
               [word (list (list i i (string-append (if (= i stars) " " "") word (if (= i (words-end s i)) "" " "))))]
               [else (list (list i (blank-from s (+ i (string-length old))) ""))]))))
;; -> the word of the next one, #f for none, or 'nowhere where there is no heading. Emacs goes from a state of #+TYP_TODO to the done one at
;; once unless the command is repeated; here each goes to the one after it.
(define (next-state d place)
  (define path (path-to (org-text-tree d) place))
  (define sequences (map append* (settings-states (org-text-settings d))))
  (cond
    [(null? path) 'nowhere]
    [else
     (define old (cadr (node-facts (last path))))
     (define rest (if old (cdr (ormap (lambda (words) (member old words)) sequences)) (car sequences)))     ; each goes round by itself
     (and (pair? rest) (car rest))]))

;; ------------------------------------------------------------------------------------------------ priorities and tags

;; The heading around `place` gets a priority, a letter or a number as text, or none for #f.
(define (set-priority d place new)
  (define h (heading-at d place))
  (and h
       (let* ([s (org-text-text d)]
              [line (words-end s (node-begin h))]
              [old (regexp-match-positions #px"\\[#[A-Za-z0-9]+\\][ ]?" s (after-state s h) line)])
         (cond [(and old new) (define inside (+ 2 (caar old)))
                              (define end (caar (regexp-match-positions #rx"\\]" s inside)))
                              (if (string=? new (substring s inside end)) '() (list (list inside end new)))]
               [old (list (list (caar old) (cdar old) ""))]
               [new (define at (after-state s h))
                    (define gap? (memv (string-ref s (sub1 at)) '(#\space #\tab)))
                    (list (list at at (string-append (if gap? "" " ") "[#" new "]" (if (= at line) "" " "))))]
               [else '()]))))
(define (state-at d place) (let ([h (heading-at d place)]) (and h (cadr (node-facts h)))))
(define (priority-at d place) (let ([h (heading-at d place)]) (and h (caddr (node-facts h)))))
;; Where a heading's words begin: after its stars and its state.
(define (after-state s h)
  (define words (blank-from s (+ (node-begin h) (car (node-facts h)))))
  (define state (cadr (node-facts h)))
  (if state (blank-from s (+ words (string-length state))) words))

;; The heading around `place` has these tags and no others. They end where the old ones ended, when there is room: many people have
;; them at the right side.
(define (set-tags d place tags)
  (define h (heading-at d place))
  (and h
       (let* ([s (org-text-text d)]
              [line (words-end s (node-begin h))]
              [old (and (pair? (cadddr (node-facts h))) (regexp-match-positions #px"[ \t]*(:[^ \t]+:)[ \t]*$" s (node-begin h) line))]
              [new (if (null? tags) "" (string-append ":" (string-join tags ":") ":"))])
         (cond [(equal? tags (cadddr (node-facts h))) '()]
               [old (define from (max (caar old) (+ (node-begin h) (car (node-facts h)) 1)))      ; the space after the stars makes it a heading
                    (define was (cadr old))
                    (define gap (max 1 (- (cdr was) from (string-length new))))
                    (define space (if (= from (car was)) 0 (if (<= (- (car was) from) 1) 1 gap)))        ; one space: they are not at the right side
                    (list (list from line (if (null? tags) "" (string-append (make-string space #\space) new))))]
               [else (list (list line line (string-append (if (memv (string-ref s (sub1 line)) '(#\space #\tab)) "" " ") new)))]))))
(define (tags-at d place) (let ([h (heading-at d place)]) (if h (or (cadddr (node-facts h)) '()) '())))

;; ------------------------------------------------------------------------------------------------ headings

;; Changes, and where the caret goes with what is moved.
(struct moved (changes caret) #:transparent)

;; The heading around `place`, with all under it, changes places with the one before or after it, of its level.
(define (move-heading-down d place) (move-heading d place #f))
(define (move-heading-up d place) (move-heading d place #t))
(define (move-heading d place up?)
  (define s (org-text-text d))
  (define tree (org-text-tree d))
  (define path (path-to tree place))
  (define h (and (pair? path) (last path)))
  (define parent (cond [(not h) #f] [(null? (cdr path)) tree] [else (list-ref path (- (length path) 2))]))
  (define (beside l) (for/first ([x (in-list l)] #:when (and (eq? (node-type x) 'headline) (= (car (node-facts x)) (car (node-facts h))))) x))
  (define other
    (and h (if up?
               (beside (cdr (memq h (reverse (node-children parent)))))
               (let ([after (cdr (memq h (node-children parent)))]) (and (pair? after) (beside (list (car after))))))))
  (and other
       (let*-values ([(a b c) (if up? (values (node-begin other) (node-begin h) (node-end h)) (values (node-begin h) (node-end h) (node-end other)))]
                     [(first-part second-part) (values (substring s a b) (substring s b c))]
                     ;; The last line of the file may have no newline: it takes the one of what goes behind it.
                     [(newline) (if (char=? (string-ref s (sub1 c)) #\newline) "" (if (string-suffix? first-part "\r\n") "\r\n" "\n"))])
         (moved (list (list a b "") (list c c (string-append newline (substring first-part 0 (- (string-length first-part) (string-length newline))))))
                (if up? (+ a (- place b)) (+ place (string-length second-part) (string-length newline)))))))

;; The heading around `place` and all under it, one level deeper or higher.
(define (demote-heading d place)
  (define h (heading-at d place))
  (and h (for/list ([x (in-list (nodes-of h 'headline))]) (list (node-begin x) (node-begin x) "*"))))
(define (promote-heading d place)
  (define h (heading-at d place))
  (and h (> (car (node-facts h)) 1) (for/list ([x (in-list (nodes-of h 'headline))]) (list (node-begin x) (add1 (node-begin x)) ""))))

;; The lines from `from` to `to` are headings of this level, or plain text for 0. Lines with nothing in them stay.
(define (set-heading-level d from to level)
  (define s (org-text-text d))
  (define n (string-length s))
  (let loop ([i (line-start s from)] [changes '()])
    (define e (line-end s i n))
    (define stars (cdar (regexp-match-positions #px"^(?:\\*+[ \t]+)?" s i e)))
    (define blank? (= (blank-from s i) (words-end s i)))
    (define new (if (zero? level) "" (string-append (make-string level #\*) " ")))
    (define all (if (or (and blank? (not (= from to))) (string=? new (substring s i stars))) changes (cons (list i stars new) changes)))
    (if (and (< e to) (< e n)) (loop (add1 e) all) (reverse all))))
;; Where the line of i ends, before its line end, which in a file from Windows is two characters; and what its line end is, or that of the file.
(define (words-end s i) (let ([e (line-end s i (string-length s))]) (if (and (> e i) (char=? (string-ref s (sub1 e)) #\return)) (sub1 e) e)))
(define (newline-at s i)
  (define last? (= (line-end s i (string-length s)) (string-length s)))
  (if (if last? (regexp-match? #rx"\r\n" s) (regexp-match? #rx"^[^\n]*\r\n" s i)) "\r\n" "\n"))
(define (line-start s i) (if (or (= i 0) (char=? (string-ref s (sub1 i)) #\newline)) i (line-start s (sub1 i))))

;; ------------------------------------------------------------------------------------------------ marks

;; The words from `from` to `to`, or the word at the caret, stand between two marks, or no longer when they did.
(define mark-types (hash "*" 'bold "/" 'italic "_" 'underline "+" 'strike-through "=" 'verbatim "~" 'code))
(define (toggle-mark d from to mark)
  (define s (org-text-text d))
  (define n (string-length s))
  (define its
    (for/last ([x (in-list (nodes-of (org-text-tree d) (hash-ref mark-types mark)))] #:when (and (<= (node-begin x) from) (<= to (- (node-end x) (node-blank x))))) x))
  (define (letter? i) (let ([c (string-ref s i)]) (or (char-alphabetic? c) (char-numeric? c) (memv c '(#\' #\u2019)))))
  (cond
    [its (define end (- (node-end its) (node-blank its)))
         (moved (list (list (node-begin its) (add1 (node-begin its)) "") (list (sub1 end) end "")) (max (node-begin its) (min (sub1 from) (- end 2))))]
    [else
     (define-values (a b)
       (if (= from to)
           (values (let back ([i from]) (if (and (> i 0) (letter? (sub1 i))) (back (sub1 i)) i)) (let on ([i to]) (if (and (< i n) (letter? i)) (on (add1 i)) i)))
           (values (let on ([i from]) (if (and (< i to) (char-whitespace? (string-ref s i))) (on (add1 i)) i)) (let back ([i to]) (if (and (> i from) (char-whitespace? (string-ref s (sub1 i)))) (back (sub1 i)) i)))))
     (cond [(< a b) (moved (list (list a a mark) (list b b mark)) (add1 from))]
           [(= from to) (moved (list (list from from (string-append mark mark))) (add1 from))]
           [else #f])]))
