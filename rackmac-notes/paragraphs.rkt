#lang racket/base
;; Paragraphs of any kind of formatted text as a Markdown note (rackmac #613): the lists, tables, headings and letters in Markdown's marks, and what would be a mark and is none
;; escaped. A Word document (from-word.rkt) and what another program copied (from-copied.rkt) come through here.
(require racket/contract/base racket/list racket/promise racket/string
         (prefix-in md: "../rackmac-markdown/main.rkt") (only-in "../rackmac-markdown/headings.rkt" inlines->text))
(provide
 (contract-out
  ;; A character, a line break as #\newline, or what is written as it is: code and pictures. link: an address, or #f.
  [struct letter ([what (or/c char? string?)] [bold? any/c] [italic? any/c] [struck? any/c] [link (or/c #f string?)])]
  ;; code: its text when all of it is code, or #f. look: what is known of it, a hasheq with some of
  ;;   heading     1 to 6
  ;;   item        (list level bullet? label), of a list's: from 1, and the number or bullet as it is shown
  ;;   label       a number that a heading shows
  ;;   goes-on     the level of the item that it is one more paragraph of
  ;;   left        how far in its words begin, in pixels, by which it goes on in an item as well
  ;;   room-after? whether there is room after it
  ;;   quote       a string, the same for those that are one quote
  ;;   line-below? whether it has a line under it, which one without words is a rule for
  ;;   align ends column-span row-span     as Rally has them: a table is the paragraphs of its cells
  [struct par ([letters (listof letter?)] [code (or/c #f string?)] [look hash?])]
  ;; lose!: is told what has no place in Markdown, such as "merged cell".
  [paragraphs->note (-> (listof par?) (-> string? any) string?)]
  [plain-words (-> string? (listof letter?))]
  [code-span (-> string? string?)]            ; words as code in a line
  [picture-mark (-> string? string? string?)])) ; what it shows, and its target

;; ---- letters ----------------------------------------------------------------------------------------

(struct par (letters code look))
(struct letter (what bold? italic? struck? link) #:transparent)
(define (raw? l) (string? (letter-what l)))
(define (space? l) (and (char? (letter-what l)) (char-whitespace? (letter-what l))))
(define (punctuation? l)
  (or (raw? l) (and (memq (char-general-category (letter-what l)) '(pc pd ps pe pi pf po sm sc sk so)) #t)))
(define (word-letter? l) (not (or (space? l) (punctuation? l))))
(define (alike? a b) (or (and (word-letter? a) (word-letter? b)) (and (punctuation? a) (punctuation? b))))

(define (without l key)
  (case key
    [(bold) (struct-copy letter l [bold? #f])]
    [(italic) (struct-copy letter l [italic? #f])]
    [else (struct-copy letter l [struck? #f])]))
(define (its l key)
  (case key [(bold) (letter-bold? l)] [(italic) (letter-italic? l)] [(struck) (letter-struck? l)] [else (letter-link l)]))

;; Asterisks count as marks only where they touch the words: not beside a space, and not between punctuation and a letter outside. So a stretch gives those at its ends up.
(define (neat letters)
  (define v (list->vector letters))
  (define n (vector-length v))
  (for ([key '(bold italic struck)])
    (let next ([from 0])
      (when (< from n)
        (cond
          [(not (its (vector-ref v from) key)) (next (add1 from))]
          [else
           (define to (let end ([i from]) (if (and (< i n) (its (vector-ref v i) key)) (end (add1 i)) i)))
           (define (poor? i outside)
             (define l (vector-ref v i))
             (or (space? l) (and (punctuation? l) (<= 0 outside (sub1 n)) (word-letter? (vector-ref v outside)))))
           (define start (let on ([i from]) (if (and (< i to) (poor? i (sub1 i))) (begin (vector-set! v i (without (vector-ref v i) key)) (on (add1 i))) i)))
           (let on ([i (sub1 to)]) (when (and (>= i start) (poor? i (add1 i))) (vector-set! v i (without (vector-ref v i) key)) (on (sub1 i))))
           (next to)]))))
  (vector->list v))

(define (written-address a)
  (regexp-replace* #px"[\\s()<>\\\\|]" a (lambda (c) (string-append "%" (string-upcase (number->string (char->integer (string-ref c 0)) 16))))))

;; Letters in the marks of Markdown. in-table?: a pipe would end the cell. Where marks of different kinds touch, a reader can take them for others. Then the words count, and there are
;; fewer marks.
(define (marked letters in-table?)
  (define (kinds letters) (filter (lambda (key) (ormap (lambda (l) (its l key)) letters)) '(struck italic bold)))
  (define (without-kind letters key) (map (lambda (l) (without l key)) letters))
  (define plain (delay (says (with-marks (foldl (lambda (key letters) (without-kind letters key)) letters (kinds letters)) in-table?))))
  (let try ([letters letters])
    (define made (with-marks letters in-table?))
    (define its-kinds (kinds letters))
    (if (or (< (length its-kinds) 2) (equal? (says made) (force plain))) made (try (without-kind letters (first its-kinds))))))
(define (says markdown)
  (for/list ([b (in-list (md:document-children (md:parse-document (string-append "x " markdown) #:extensions md:all-extensions)))]) (if (or (md:paragraph? b) (md:heading? b)) (inlines->text (md:block-inlines b)) b)))
(define (with-marks letters in-table?)
  (define out (open-output-string))
  (define (put s) (write-string s out))
  ;; keys: what no mark round these says yet
  (let within ([letters (neat letters)] [keys '(link bold italic struck)])
    (define nested? (< (length (remq 'link keys)) 3))
    (let next ([letters letters] [before #f])
      (unless (null? letters)
        (define (stretch key)
          (define value (its (first letters) key))
          (if value (length (takef letters (lambda (l) (equal? (its l key) value)))) 0))
        ;; the longest is outside of the others, and a link of all
        (define key (cond [(null? keys) #f] [(and (memq 'link keys) (its (first letters) 'link)) 'link] [else (argmax stretch keys)]))
        (cond
          [(or (not key) (zero? (stretch key)))
           (define plain (takef letters (lambda (l) (not (ormap (lambda (k) (its l k)) keys)))))
           (define others (drop letters (length plain)))
           (plain! plain #:before-link? (and (pair? others) (letter-link (first others))) #:in-link? (not (memq 'link keys)) #:in-table? in-table?
                   #:ends? (and (null? others) (= (length keys) 4)) put)
           (next others (last plain))]
          ;; inside of another mark, one in the middle of a word, or of signs, could be read as the end of that
          [(and nested? (not (eq? key 'link))
                (let-values ([(inside after) (split-at letters (stretch key))])
                  (or (and before (alike? before (first inside))) (and (pair? after) (alike? (last inside) (first after))))))
           (define-values (inside others) (split-at letters (stretch key)))
           (next (append (map (lambda (l) (without l key)) inside) others) before)]
          [else
           (define-values (inside others) (split-at letters (stretch key)))
           (define mark (case key [(bold) "**"] [(italic) "*"] [(struck) "~~"] [else "["]))
           (define address (letter-link (first inside)))
           (cond
             [(and (eq? key 'link) (andmap (lambda (l) (char? (letter-what l))) inside) (equal? (list->string (map letter-what inside)) address) (regexp-match? #px"^https?://[^\\s<>|]+$" address))
              (put (format "<~a>" address))]
             [else
              (put mark)
              (within inside (remq key keys))
              (put (if (eq? key 'link) (format "](~a)" (written-address address)) mark))])
           (next others (last inside))]))))
  (get-output-string out))

(define (plain! letters put #:before-link? before-link? #:in-link? in-link? #:in-table? in-table? #:ends? ends?)
  (define v (list->vector (map letter-what letters)))
  (define n (vector-length v))
  (define (at i) (and (<= 0 i (sub1 n)) (let ([c (vector-ref v i)]) (and (char? c) c))))
  ;; a line to write on, as in "Name: ____", is no mark
  (define (alone? i)
    (define (past i by) (let on ([i i]) (if (eqv? (at i) #\_) (on (+ i by)) i)))
    (define-values (before after) (values (past i -1) (past i 1)))
    (and (at before) (char-whitespace? (at before)) (if (at after) (char-whitespace? (at after)) (and ends? (= after n)))))
  (define (word? c) (and c (or (char-alphabetic? c) (char-numeric? c))))
  (for ([c (in-vector v)] [i (in-naturals)])
    (define after (at (add1 i)))
    (cond
      [(string? c) (put c)]
      [else
       (define mark?
         (case c
           [(#\\ #\` #\* #\[ #\~) #t]
           [(#\]) in-link?]
           [(#\|) in-table?]
           [(#\_) (not (or (and (word? (at (sub1 i))) (word? after)) (alone? i)))]
           [(#\<) (or (not after) (char-alphabetic? after) (memv after '(#\/ #\! #\?)))]
           [(#\&) (regexp-match? #px"^&#?[0-9A-Za-z]+;" (list->string (for/list ([k (in-range i (min n (+ i 40)))] #:break (not (at k))) (at k))))]
           [(#\#) (and after (or (char-alphabetic? after) (char-numeric? after)) (not (word? (at (sub1 i)))))]
           [(#\!) (and (= i (sub1 n)) before-link?)]
           [else #f]))
       (when mark? (put "\\"))
       (put (string c))])))

(define (trimmed letters)
  (dropf-right (dropf letters space?) space?))
;; A line that would begin a heading, a quote, a list or a table does not.
(define (safe-line s)
  (define line (string-trim s #:right? #f))
  (cond [(regexp-match #px"^([0-9]{1,9})([.)](?:\\s.*|))$" line) => (lambda (m) (string-append (second m) "\\" (third m)))]
        [(regexp-match? #px"^(?:#{1,6}(?:\\s|$)|>|[-+](?:\\s|$)|(?:_\\s*){3,}$|--|=|[|]|:-)" line) (string-append "\\" line)]
        [else line]))
(define (->lines letters)
  (define all (map safe-line (string-split (marked (trimmed letters) #f) "\n" #:trim? #f)))
  (if (null? all) '() (append (map (lambda (l) (string-append l "\\")) (drop-right all 1)) (list (last all)))))
(define (->line letters #:break [between " "] #:in-table? [in-table? #f])
  (string-join (map string-trim (string-split (marked (trimmed letters) in-table?) "\n" #:trim? #f)) between))
(define (plain-words s) (for/list ([c (in-string s)]) (letter (if (char-whitespace? c) #\space c) #f #f #f #f)))
;; What all of it is, is how its style looks and says nothing of its words.
(define (unless-all letters . keys)
  (for/fold ([letters letters]) ([key (in-list keys)])
    (if (andmap (lambda (l) (or (space? l) (its l key))) letters) (map (lambda (l) (without l key)) letters) letters)))

;; ---- paragraphs -------------------------------------------------------------------------------------

(define (look p key [default #f]) (hash-ref (par-look p) key default))

(define (code-span s)
  (define longest (apply max 0 (map string-length (regexp-match* #rx"`+" s))))
  (define fence (make-string (add1 longest) #\`))
  (define room (if (regexp-match? #px"^`|`$|^ .*\\S.* $" s) " " ""))
  (string-append fence room s room fence))

(define (picture-mark about target) (format "![~a](~a)" (->line (plain-words about) #:in-table? #t) target))
(define boxes '(("\u2610" . " ") ("\u2611" . "x") ("\u2612" . "-") ("\u25EA" . "/")))

(define (paragraphs->note pars lose!)
  ;; ---- lines of the note
  (define out '())                  ; newest first
  (define (put-lines! lines indent #:close? [close? #f])
    (unless (or close? (null? out)) (set! out (cons "" out)))
    (for ([l (in-list lines)]) (set! out (cons (if (string=? l "") "" (string-append indent l)) out))))

  ;; The lists that the place is in, innermost first. wide: how far in their words stand here. left: there. kind: bullet, or what comes after a number. more?: whether room follows.
  (struct item (level wide left kind mark number roomy?))
  (define stack '())
  (define after-item? #f)           ; whether the last thing is an item's first line
  (define (indent) (make-string (for/sum ([i (in-list stack)]) (item-wide i)) #\space))
  (define (leave! still?)           ; -> the outermost that is left behind, or #f
    (let next ([gone #f]) (if (and (pair? stack) (not (still? (first stack)))) (let ([i (first stack)]) (set! stack (rest stack)) (next i)) gone)))
  (define (block! lines)
    (put-lines! lines (indent))
    (set! after-item? #f))

  (define (list-item! p its-item roomy?)
    (define-values (level marked? label) (apply values its-item))
    (define as-number (and (not marked?) (regexp-match #px"^([0-9]{1,9})([.)])$" label)))
    (define before (leave! (lambda (i) (< (item-level i) level))))
    (define its-letters (trimmed (par-letters p)))
    (cond
      [(or marked? as-number)
       (define kind (if marked? 'bullet (third as-number)))
       (define its-number (and as-number (string->number (second as-number))))
       (define goes-on? (and before (equal? (eq? kind 'bullet) (eq? (item-kind before) 'bullet))))
       ;; two lists beside each other would be one with the same mark
       (define mark
         (cond [marked? "-"]
               [(and goes-on? (= its-number (add1 (item-number before)))) (item-mark before)]
               [(and goes-on? (equal? (item-mark before) kind)) (if (string=? kind ".") ")" ".")]
               [else kind]))
       (define-values (task words)
         (cond [(and marked? (assoc label boxes)) => (lambda (b) (values (cdr b) its-letters))]
               [(and (pair? its-letters) (char? (letter-what (first its-letters))) (assoc (string (letter-what (first its-letters))) boxes))
                => (lambda (b) (values (cdr b) (trimmed (rest its-letters))))]
               [else (values #f its-letters)]))
       (define start (string-append (if marked? mark (format "~a~a" its-number mark)) " "))
       (define lines (let ([l (->lines words)]) (if (null? l) '("") l)))
       (define wide (string-length start))
       (define first-line (string-append start (if task (format "[~a] " task) "") (first lines)))
       ;; an item beside its list's last one, or inside of one, needs no room, but a number other than 1 and an empty one would go on the words above
       (define close? (and after-item? (if before (not (item-roomy? before)) (and (pair? stack) (not (item-roomy? (first stack))) (pair? words) (or marked? (= its-number 1))))))
       (put-lines! (cons (string-trim first-line #:left? #f) (map (lambda (l) (string-append (make-string wide #\space) l)) (rest lines))) (indent) #:close? close?)
       (set! stack (cons (item level wide (look p 'left 0) kind mark its-number roomy?) stack))
       (set! after-item? #t)]
      [else (paragraph! (append (plain-words (string-append label " ")) its-letters))]))
  (define (paragraph! letters)
    (define lines (->lines letters))
    (unless (null? lines) (block! lines)))

  ;; One that is as far in as the words of an item goes on in it, and so does one that says which level it is in.
  (define (go-on-in-item! p)
    (define-values (left level) (values (look p 'left 0) (look p 'goes-on)))
    (leave! (lambda (i) (if level (<= (item-level i) level) (and (> left 0) (> (item-left i) 0) (>= left (- (item-left i) 2)))))))

  (define (blocks! pars)
    (unless (null? pars)
      (define p (first pars))
      (define words (trimmed (par-letters p)))
      (define its-item (look p 'item))
      (define level (look p 'heading))
      (define (while-they yes?) (splitf-at pars yes?))
      (cond
        [(look p 'ends) (define-values (its others) (table-from pars)) (table! its) (blocks! others)]
        [(par-code p)
         (define-values (its others) (while-they (lambda (q) (and (par-code q) (not (look q 'ends)) (= (look q 'left 0) (look p 'left 0)) (eqv? (look q 'goes-on) (look p 'goes-on))))))
         (define lines (append* (map (lambda (q) (regexp-split #rx"\n" (string-trim (par-code q) "\n" #:left? #f))) its)))
         (define fence (make-string (add1 (apply max 2 (map string-length (regexp-match* #rx"`+" (string-join lines "\n"))))) #\`))
         (go-on-in-item! p)
         (block! (append (list fence) lines (list fence)))
         (blocks! others)]
        [(and (null? words) (look p 'line-below?)) (go-on-in-item! p) (block! '("***")) (blocks! (rest pars))]
        [(and (null? words) (not its-item)) (blocks! (rest pars))]
        [(and level (pair? words))
         (leave! (lambda (_) #f))
         (define bare (unless-all words 'bold 'italic))
         (define label (look p 'label))
         (define numbered (if label (append (plain-words (string-append label " ")) bare) bare))
         (define line (->line numbered))
         (block! (list (string-append (make-string level #\#) " " (regexp-replace #px"(^|\\s)(#+)$" line "\\1\\\\\\2"))))
         (blocks! (rest pars))]
        [its-item
         (define next (and (pair? (rest pars)) (second pars)))
         ;; room before an item of another level says little: Word has it wherever the style is another
         (define roomy? (and next (look p 'room-after?) (look next 'item) (eqv? (first (look next 'item)) (first its-item))))
         (list-item! p its-item roomy?)
         (blocks! (rest pars))]
        [(look p 'quote)
         (define-values (its others) (while-they (lambda (q) (and (equal? (look q 'quote) (look p 'quote)) (not (look q 'ends)) (not (look q 'item)) (not (par-code q))))))
         (go-on-in-item! p)
         (define lines (add-between (filter pair? (map (lambda (q) (->lines (unless-all (trimmed (par-letters q)) 'bold 'italic))) its)) '("")))
         (block! (map (lambda (l) (string-trim (string-append "> " l) #:left? #f)) (append* lines)))
         (blocks! others)]
        [else (go-on-in-item! p) (paragraph! words) (blocks! (rest pars))])))

  ;; ---- tables
  (define (table-from pars)         ; -> its rows of cells, each a list of paragraphs; and what follows it
    (let next ([pars pars] [cell '()] [row '()] [rows '()])
      (cond
        [(null? pars) (values (reverse rows) '())]
        [else
         (define p (first pars))
         (case (look p 'ends)
           [(table) (values (reverse rows) (rest pars))]
           [(row) (next (rest pars) '() '() (if (null? row) rows (cons (reverse row) rows)))]
           [(cell) (next (rest pars) '() (cons (reverse (cons p cell)) row) rows)]
           [else (next (rest pars) (cons p cell) row rows)])])))
  (define (table! rows)
    (define columns (apply max 0 (map length rows)))
    (define cells (append* rows))
    (define (spans? p) (or (look p 'column-span) (look p 'row-span)))
    (define (cell->line cell)
      (string-join
       (filter (lambda (s) (not (string=? s "")))
               (for/list ([p (in-list cell)])
                 (define label (let ([i (look p 'item)]) (if i (third i) (look p 'label))))
                 (->line (append (if label (plain-words (string-append label " ")) '()) (par-letters p)) #:break "<br>" #:in-table? #t)))
       "<br>"))
    (define (header cell) (map (lambda (p) (struct-copy par p [letters (unless-all (par-letters p) 'bold)])) cell))
    (define (written cells) (string-append "| " (string-join (append cells (for/list ([_ (in-range (- columns (length cells)))]) "")) " | ") " |"))
    (define (line-under column)
      (define its (for*/list ([row (in-list rows)] #:when (< column (length row)) [p (in-list (list-ref row column))] #:when (pair? (trimmed (par-letters p)))) (look p 'align)))
      (define align (and (pair? its) (first its) (andmap (lambda (a) (eq? a (first its))) its) (first its)))
      (case align [(center) ":---:"] [(end) "---:"] [else "---"]))
    (cond
      [(andmap (lambda (cell) (andmap (lambda (p) (null? (trimmed (par-letters p)))) cell)) cells) (void)]
      [(= (length cells) 1)                 ; a frame round some paragraphs
       (blocks! (for/list ([p (in-list (first cells))]) (struct-copy par p [look (hash-remove (par-look p) 'ends)])))]
      [else
       (for ([p (in-list (append* cells))] #:when (spans? p)) (lose! "merged cell"))
       (leave! (lambda (_) #f))
       (block! (list* (written (map (lambda (c) (cell->line (header c))) (first rows)))
                      (string-append "| " (string-join (for/list ([c (in-range columns)]) (line-under c)) " | ") " |")
                      (map (lambda (row) (written (map cell->line row))) (rest rows))))]))

  (blocks! pars)
  (if (null? out) "" (string-append (string-join (reverse out) "\n") "\n")))
