#lang racket/base
;; A Word document as a note (rackmac #613): the way back from word.rkt, for documents of any program. It has the words and what Markdown says of them: headings, lists, quotes, code,
;; tables, links, pictures, bold, italic and struck letters. Tracked changes are accepted. What Markdown has no place for is named, so that nothing goes without a word.
;;
;; A number that Markdown cannot write, such as "(a)" or "2.1", is there as words: what refers to it still finds it.
(require racket/contract/base racket/list racket/promise racket/string
         (prefix-in md: "../rackmac-markdown/main.rkt") (only-in "../rackmac-markdown/headings.rkt" inlines->text slug)
         (only-in "../rackmac-docx/main.rkt" all-paragraphs docx-body docx-comments docx-formatting docx-list-kind docx->text docx? formatting-styles para-id para-kids para-ppr rev-kids rev? with-all-answered
                  word-text-settings word-text-string wrap-kids wrap? x-name x? docx-report content-item-what)
         (only-in "../rackmac-docx/styles.rkt" style-display-name) (only-in "../rackmac-docx/xml.rkt" x-attr x-kid))
(provide
 (contract-out
  ;; The note, and what is not in it, in words such as "2 comments". picture: what stands for one of the document's pictures, charts and drawings, given as the value of its word-object
  ;; (rackmac-docx/text.rkt): the target of a picture and what it shows, words to be put there, or #f when it cannot be shown.
  [docx->note (->* (docx?) (#:picture (-> list? (or/c #f string? (cons/c string? string?)))) (values string? (listof string?)))]))

;; ---- letters ----------------------------------------------------------------------------------------

;; A character, a line break as #\newline, or what is written as it is: code and pictures. link: an address, or #f.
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

;; ---- the document, by paragraphs ---------------------------------------------------------------------

;; letters, as above; code: its text when all of it is code, or #f; look: what is said of its break.
(struct par (letters code look))
(define (look p key [default #f]) (hash-ref (par-look p) key default))

(define monospaced #px"^(?i:consolas|courier|menlo|monaco|andale mono|lucida console|cascadia|jetbrains mono|fira code|fira mono|source code|sf mono|dejavu sans mono|liberation mono|ubuntu mono|roboto mono)")
(define keys-read '(bold italic strike link word-hidden deleted word-object word-break word-font word-position list-level word-number word-style word-outline align ends column-span row-span
                    indent-start space-after word-borders word-paragraph))
(define raised (for/hasheqv ([c "0123456789+-=()n"] [r "\u2070\u00B9\u00B2\u00B3\u2074\u2075\u2076\u2077\u2078\u2079\u207A\u207B\u207C\u207D\u207E\u207F"]) (values c r)))
(define lowered (for/hasheqv ([c "0123456789+-=()"] [r "\u2080\u2081\u2082\u2083\u2084\u2085\u2086\u2087\u2088\u2089\u208A\u208B\u208C\u208D\u208E"]) (values c r)))

(define (code-span s)
  (define longest (apply max 0 (map string-length (regexp-match* #rx"`+" s))))
  (define fence (make-string (add1 longest) #\`))
  (define room (if (regexp-match? #px"^`|`$|^ .*\\S.* $" s) " " ""))
  (string-append fence room s room fence))

(define (docx->note d0 #:picture [picture (lambda (_) #f)])
  (define d (with-all-answered d0 'accept))
  (define t (docx->text d))
  (define text (word-text-string t))
  (define end (string-length text))
  (define said (make-vector end (hasheq)))
  (for* ([s (in-list (word-text-settings t))] #:when (memq (third s) keys-read) [i (in-range (first s) (second s))])
    (vector-set! said i (hash-set (vector-ref said i) (third s) (fourth s))))
  (define styles (formatting-styles (docx-formatting d)))
  (define (style-of h) (let ([id (hash-ref h 'word-style #f)]) (string-downcase (or (and id (or (style-display-name styles id) id)) ""))))

  ;; what is not in the note -> how often
  (define lost (make-hash))
  (define (lose! what) (hash-update! lost what add1 0))
  (define notes '())                ; (cons label words), newest first

  ;; A document that is all in such a font has no code because of it.
  (define (mono? h) (regexp-match? monospaced (hash-ref h 'word-font "")))
  (define font-tells? (< (* 2 (for/sum ([h (in-vector said)]) (if (mono? h) 1 0))) end))

  (define (bullet? number) (eq? (docx-list-kind d (first number) (min 8 (second number))) 'bullet))
  (define (label-in-words number) (and number (not (string=? (third number) "")) (not (bullet? number)) (third number)))

  ;; ---- where links inside the document lead: the bookmark's heading, by its words
  (define (bookmarks-in kids)
    (append* (for/list ([k (in-list kids)])
               (cond [(and (x? k) (eq? (x-name k) 'w:bookmarkStart)) (list (x-attr k 'w:name))] [(wrap? k) (bookmarks-in (wrap-kids k))] [(rev? k) (bookmarks-in (rev-kids k))] [else '()]))))
  (define headings                  ; the id of a paragraph -> its words, for headings
    (let next ([from 0] [i 0] [found (hash)])
      (cond
        [(= i end) found]
        [(not (char=? (string-ref text i) #\newline)) (next from (add1 i) found)]
        [else
         (define h (vector-ref said i))
         (define id (and (hash-ref h 'word-outline #f) (hash-ref h 'word-paragraph #f)))
         (define label (label-in-words (hash-ref h 'word-number #f)))
         (next (add1 i) (add1 i) (if id (hash-set found id (string-append (if label (string-append label " ") "") (substring text from i))) found))])))
  (define places (for*/hash ([p (in-list (all-paragraphs (docx-body d)))] [words (in-value (hash-ref headings (para-id p) #f))] #:when words [name (in-list (bookmarks-in (para-kids p)))])
                   (values name (slug words))))
  (define moved-in (for/hash ([p (in-list (all-paragraphs (docx-body d)))] #:when (and (para-ppr p) (x-kid (para-ppr p) 'w:ind))) (values (para-id p) #t)))       ; by itself, and not by its style
  (define (address a) (if (regexp-match? #rx"^#" a) (let ([its (hash-ref places (substring a 1) #f)]) (and its (string-append "#" its))) a))

  ;; ---- what stands in the text for a thing that is not letters
  (define (object->letters value link)
    (define-values (what label detail) (apply values value))
    (define (words s) (map (lambda (l) (struct-copy letter l [link link])) (plain-words s)))
    (case what
      [(footnote endnote) (define number (if (pair? detail) (first detail) "?"))
                          (set! notes (cons (list what number (if (pair? detail) (second detail) "")) notes))
                          (words (list->string (for/list ([c (in-string number)]) (hash-ref raised c c))))]
      [(form-checkbox) (words (if (eq? detail 'checked) "\u2611" "\u2610"))]
      [(image chart shape group canvas drawing vml-shape text-box smartart embedded)
       (define its (picture value))
       (cond [(pair? its) (list (letter (format "![~a](~a)" (->line (plain-words (cdr its)) #:in-table? #t) (car its)) #f #f #f link))]
             [its (words its)]
             [else (lose! (string-downcase label))
                   (words (format "[~a]" (let ([about (cond [(string? detail) detail] [(pair? detail) (fourth detail)] [else #f])]) (if (and (string? about) (not (string=? about ""))) (format "~a: ~a" label about) label))))])]
      [else (cond [(and (string? detail) (not (string=? detail ""))) (words detail)] [else (lose! (string-downcase label)) '()])]))

  ;; ---- paragraphs
  (define (read-paragraph from at)          ; at: of its break
    (define h (vector-ref said at))
    (define kept (for/list ([i (in-range from at)] #:unless (let ([h (vector-ref said i)]) (or (hash-ref h 'word-hidden #f) (hash-ref h 'deleted #f) (eq? (hash-ref h 'word-break #f) 'page)))) i))
    (define (shown? i) (not (or (char-whitespace? (string-ref text i)) (hash-ref (vector-ref said i) 'word-object #f))))
    (define style (style-of h))
    (define words (filter shown? kept))
    (define object? (ormap (lambda (i) (hash-ref (vector-ref said i) 'word-object #f)) kept))
    (define code?
      (and (pair? words) (not object?) (not (hash-ref h 'word-number #f)) (not (hash-ref h 'word-outline #f))
           (or (regexp-match? #px"\\b(?:code|preformatted|verbatim)\\b" style) (and font-tells? (andmap (lambda (i) (mono? (vector-ref said i))) words)))))
    (define (coded? i) (and font-tells? (shown? i) (mono? (vector-ref said i))))
    (define letters
      (let next ([l kept])
        (cond
          [(null? l) '()]
          [else
           (define i (first l))
           (define its-look (vector-ref said i))
           (define link (let ([a (hash-ref its-look 'link #f)]) (and a (address a))))
           (define (has key) (and (hash-ref its-look key #f) #t))
           (define (made what) (letter what (has 'bold) (has 'italic) (has 'strike) link))
           (define value (hash-ref its-look 'word-object #f))
           (cond
             [value (append (object->letters value link) (next (rest l)))]
             [(coded? i)
              ;; code goes on over the spaces in it
              (define-values (its-code others)
                (splitf-at l (lambda (k) (and (mono? (vector-ref said k)) (not (char=? (string-ref text k) #\newline)) (equal? (hash-ref (vector-ref said k) 'link #f) (hash-ref its-look 'link #f))))))
              (define code (dropf-right its-code (lambda (k) (char-whitespace? (string-ref text k)))))
              (append (list (made (code-span (list->string (map (lambda (k) (string-ref text k)) code)))))
                      (map (lambda (_) (letter #\space #f #f #f link)) (drop its-code (length code))) (next others))]
             [else
              (define c (string-ref text i))
              (define placed (hash-ref (case (hash-ref its-look 'word-position #f) [(super) raised] [(sub) lowered] [else (hasheqv)]) c c))
              (cons (made (if (memv placed '(#\tab #\page)) #\space placed)) (next (rest l)))])])))
    (par letters (and code? (list->string (map (lambda (i) (string-ref text i)) kept))) h))
  (define pars
    (let next ([from 0] [i 0])
      (cond [(= i end) '()]
            [(and (char=? (string-ref text i) #\newline) (not (eq? (hash-ref (vector-ref said i) 'word-break #f) 'line)) (not (hash-ref (vector-ref said i) 'deleted #f)))
             (cons (read-paragraph from i) (next (add1 i) (add1 i)))]
            [else (next from (add1 i))])))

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

  (define (list-item! p number level roomy?)
    (define label (third number))
    (define marked? (bullet? number))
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
       (set! stack (cons (item level wide (look p 'indent-start 0) kind mark its-number roomy?) stack))
       (set! after-item? #t)]
      [else (paragraph! (append (plain-words (string-append label " ")) its-letters))]))
  (define (paragraph! letters)
    (define lines (->lines letters))
    (unless (null? lines) (block! lines)))

  ;; One that is as far in as the words of an item goes on in it. A quote is further in by its style.
  (define (go-on-in-item! p #:quote? [quote? #f])
    (define left (if (and quote? (not (hash-ref moved-in (look p 'word-paragraph) #f))) 0 (look p 'indent-start 0)))
    (leave! (lambda (i) (and (> left 0) (> (item-left i) 0) (>= left (- (item-left i) 2))))))

  (define (blocks! pars)
    (unless (null? pars)
      (define p (first pars))
      (define style (style-of (par-look p)))
      (define words (trimmed (par-letters p)))
      (define number (let ([n (look p 'word-number)]) (and n (not (string=? (third n) "")) n)))
      (define level (cond [(look p 'word-outline) => values] [(string=? style "title") 1] [else #f]))
      (define quoted? (regexp-match? #px"^(?:intense |block )?(?:quote|text)$" style))
      (define (while-they yes?) (splitf-at pars yes?))
      (cond
        [(look p 'ends) (define-values (its others) (table-from pars)) (table! its) (blocks! others)]
        [(or (regexp-match? #px"^(?:toc|table of contents) ?(?:[0-9]|heading)$" style))
         (define-values (_its others) (while-they (lambda (p) (regexp-match? #px"^(?:toc|table of contents) ?(?:[0-9]|heading)$" (style-of (par-look p))))))
         (lose! "table of contents")
         (blocks! others)]
        [(par-code p)
         (define-values (its others) (while-they (lambda (q) (and (par-code q) (not (look q 'ends)) (= (look q 'indent-start 0) (look p 'indent-start 0))))))
         (define lines (append* (map (lambda (q) (string-split (string-trim (par-code q) "\n" #:left? #f) "\n" #:trim? #f)) its)))
         (define fence (make-string (add1 (apply max 2 (map string-length (regexp-match* #rx"`+" (string-join lines "\n"))))) #\`))
         (go-on-in-item! p)
         (block! (append (list fence) lines (list fence)))
         (blocks! others)]
        [(and (null? words) (let ([b (look p 'word-borders)]) (and b (hash-ref b 'bottom #f)))) (go-on-in-item! p) (block! '("***")) (blocks! (rest pars))]
        [(and (null? words) (not number)) (blocks! (rest pars))]
        [(and level (pair? words))
         (leave! (lambda (_) #f))
         (define bare (unless-all words 'bold 'italic))
         (define label (label-in-words number))
         (define numbered (if label (append (plain-words (string-append label " ")) bare) bare))
         (define line (->line numbered))
         (block! (list (string-append (make-string level #\#) " " (regexp-replace #px"(^|\\s)(#+)$" line "\\1\\\\\\2"))))
         (blocks! (rest pars))]
        [number
         (define next (and (pair? (rest pars)) (second pars)))
         ;; room before an item of another level says little: Word has it wherever the style is another
         (define roomy? (and next (look next 'word-number) (eqv? (look next 'list-level) (look p 'list-level)) (positive? (look p 'space-after 0))))
         (list-item! p number (look p 'list-level (add1 (second number))) roomy?)
         (blocks! (rest pars))]
        [quoted?
         (define-values (its others) (while-they (lambda (q) (and (string=? (style-of (par-look q)) style) (not (look q 'ends)) (not (look q 'word-number)) (not (par-code q))))))
         (go-on-in-item! p #:quote? #t)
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
                 (define label (let ([n (look p 'word-number)]) (and n (not (string=? (third n) "")) (third n))))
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
  (unless (null? notes)
    (leave! (lambda (_) #f))
    (block! '("***"))
    (for ([n (in-list (reverse notes))])
      (paragraph! (append (plain-words (string-append (list->string (for/list ([c (in-string (second n))]) (hash-ref raised c c))) " ")) (plain-words (third n))))))
  (define others
    (append (let ([n (length (docx-comments d0))]) (if (zero? n) '() (list (counted n "comment"))))
            (for/list ([(what n) (in-hash lost)]) (if (string=? what "table of contents") "the table of contents" (counted n what)))
            (if (ormap (lambda (i) (eq? (content-item-what i) 'header-footer)) (docx-report d)) '("headers and footers") '())))
  (values (if (null? out) "" (string-append (string-join (reverse out) "\n") "\n")) (sort others string<?)))

(define boxes '(("\u2610" . " ") ("\u2611" . "x") ("\u2612" . "-") ("\u25EA" . "/")))
(define (counted n what) (if (= n 1) (format "~a ~a" (if (regexp-match? #rx"^[aeiou]" what) "an" "a") what) (format "~a ~a~a" n what (if (regexp-match? #rx"x$" what) "es" "s"))))
