#lang racket/base
;; What is in an RTF file, with the bytes that each part of it stands in (docs/RTF.md).
;;
;; An RTF file is a stream: a word holds for all that comes after it, over the ends of paragraphs, until the group ends that it is in or a word such as \pard or \plain takes it back.
;; So what a paragraph looks like is not in the paragraph alone. Here each one is a `unit`: the bytes from the end of the one before to its own end, and what was in effect
;; where it begins. With these from-word.rkt can write one anew and leave its neighbours as they are.
;;
;; What is in effect is kept as the words themselves, known here or not, for a paragraph that is written anew is to keep also those that nothing here understands.
;; Nothing in a file is run, opened or fetched: a field's instruction is only a string, and an object of another program only a place in the bytes.
(require racket/contract/base racket/list racket/string (only-in "../rackmac-docx/code-pages.rkt" code-page-of decode) (only-in "../rackmac-docx/office-file.rkt" refuse-file) (only-in "../rackmac-svg/main.rkt" looks-like-drawing?) "lex.rkt" "words.rkt")
(provide
 ;; A word in effect. prefix: the words before it that say which letters it is for, #f or a list of three. number: or #f. from, to: its bytes.
 (struct-out entry)
 ;; What is in effect somewhere: entries, the last one first. fallback: how many letters stand after each \u for programs that cannot read it.
 (struct-out state)
 ;; What stands in a paragraph.
 (struct-out words-item)       ; letters. look: the entries for letters
 (struct-out thing)            ; all else. kind: see below. spans: where its bytes are, a list of (from . to). data: by its kind
 (struct-out field)            ; a field with a result. The first `thing` of kind 'field-begin and the one of kind 'field-end have it as their data
 (struct-out unit) (struct-out section) (struct-out story)
 (struct-out font) (struct-out style) (struct-out list-level) (struct-out a-list) (struct-out override)
 (struct-out rtf)
 (struct-out group)             ; what is in braces, as it is: bytes, places of letters (from . to), entries and groups. A \*\pn has one as its number
 (contract-out
  [group-words (-> bytes? group? string?)]                     ; the letters in it, a bullet from a font of signs as it is there
  [read-rtf (-> bytes? rtf?)]                                  ; or exn:fail:user
  [entries? (-> any/c boolean?)]
  [number-of (-> entries? symbol? (or/c #f exact-integer?))]     ; of the last word of this name; #f too where it has no number
  [entry-named (-> entries? symbol? (or/c #f entry?))]
  [switched-on? (-> entries? symbol? boolean?)]))      ; such as \b, but not \b0

;; Kinds of things: tab line page column hidden bookmark-start bookmark-end field-begin field-end page-number picture object note note-number comment comment-start comment-end
(struct entry (name prefix number from to))
(struct state (paragraph letters fallback prefix))
(struct words-item (string look))
(struct thing (kind spans look data))
(struct field (from instruction inside after to split?) #:mutable)     ; from..inside: before its result; after..to: behind it
;; end: 'paragraph 'cell 'nested-cell 'section, or 'text for the last one where nothing ends it, or 'row and 'nested-row, which have no letters.
;; entry-states: what is in effect where it begins, for the text and for each group that is open there, the innermost last. paragraph, letters: in effect at its end.
;; row: the entries of the row that it is in or ends. defined?: whether the row is defined in these very bytes, before any words. fresh?: whether it begins with \pard and \plain, which are in no group.
;; glued?: whether it is one with the next, as a field goes on over its end. open-after: how many groups are open behind it.
;; label: the bytes (from . to) of the group with its number or bullet for programs that know no lists, or #f. settles?: whether something of its section is said in it.
(struct unit (n from to end entry-states paragraph letters items row defined? fresh? glued? open-after section level label settles?))
;; entries: the last first. stories: (cons name story), such as headerr. n: from 0
(struct section (n entries stories))
;; units: in order. from: where the first one begins. to: where the last one ends, for bytes between there and `end`, the brace that closes the group, are of no paragraph.
(struct story (units from to end end-states))
(struct font (number name page))
(struct style (number kind name paragraph letters based-on next))         ; kind: 'paragraph 'letters 'other
(struct list-level (format start text follow paragraph letters font))      ; text: a string in which a letter under U+0009 stands for the number of that level
(struct a-list (id levels))
(struct override (number list-id starts))                  ; starts: level -> number
;; prelude-end: where the text begins. places: symbol -> where the table of this name ends, before its brace. words: name -> number, of the whole file.
(struct rtf (bytes prelude-end places fonts colors styles lists overrides authors words story sections apple?))

(define most-bytes (* 256 1024 1024))
(define most-letters 20000000)
(define most-units 1000000)
(define deepest 1000)
(define most-row-words 5000)
(define most-repeats 1000)            ; how many words of a look, when there can be several of one kind
(define (too-long) (refuse-file "it has more text than Rackmac can show."))

;; A list of entry. Its elements are not looked at each time, as these are asked for again and again.
(define entries? list?)
(define (entry-named entries name) (for/first ([e (in-list entries)] #:when (eq? (entry-name e) name)) e))
(define (number-of entries name) (let ([e (entry-named entries name)]) (and e (entry-number e))))
(define (switched-on? entries name) (let ([e (entry-named entries name)]) (and e (not (eqv? (entry-number e) 0)))))

;; ---- small groups, as trees -------------------------------------------------------------------------

;; What is in a group: bytes, entries, and (group star? items). The lexer stands behind its brace, and then behind that of its end.
(struct group (star? items from to))
(define (tree! l [depth 0])
  (when (> depth 200) (refuse-file "its groups are nested too deeply."))
  (define from (lexer-from l))
  (let loop ([items '()] [star? #f])
    (define (end) (group star? (reverse items) from (lexer-to l)))
    (case (next! l)
      [(end close) (end)]
      [(open) (loop (cons (tree! l (add1 depth)) items) star?)]
      [(text) (loop (cons (cons (lexer-from l) (lexer-to l)) items) star?)]
      [(hex) (loop (cons (bytes (lexer-number l)) items) star?)]
      [(word) (loop (cons (entry (lexer-word l) #f (lexer-number l) (lexer-from l) (lexer-to l)) items) star?)]
      [(symbol) (cond [(and (eqv? (lexer-number l) 42) (null? items)) (loop items #t)]
                      [else (loop (cons (bytes (lexer-number l)) items) star?)])]
      [else (loop items star?)])))
(define (first-word g) (for/first ([i (in-list (group-items g))] #:when (entry? i)) (entry-name i)))
(define (is? g name) (and (group? g) (eq? (first-word g) name)))
(define (words-in g) (filter entry? (group-items g)))
(define (groups-in g) (filter group? (group-items g)))

;; The letters in it, in its other groups too, but for those that begin with \*.
(define (string-in bs items page [fallback 1])
  (define out (open-output-string))
  (define held (open-output-bytes))
  (define (flush!) (define b (get-output-bytes held #t)) (unless (zero? (bytes-length b)) (write-string (if (eq? page 'bullets) (list->string (for/list ([c (in-bytes b)]) (integer->char (if (< c 128) c (+ #xF000 c))))) (or (decode b page) (bytes->string/latin-1 b))) out)))
  (define high #f)
  (define skip 0)
  (let say ([items items])
    (for ([i (in-list items)])
      (cond
        [(or (bytes? i) (pair? i))
         (define-values (b from to) (if (pair? i) (values bs (car i) (cdr i)) (values i 0 (bytes-length i))))
         (define past (min skip (- to from)))
         (set! skip (- skip past))
         (write-bytes b held (+ from past) to)]
        [(entry? i)
         (case (entry-name i)
           [(u) (flush!)
                (define-values (c rest) (letter-of (or (entry-number i) 0) high))
                (when c (write-char c out))
                (set! high rest)
                (set! skip fallback)]
           [(uc) (set! fallback (max 0 (min 100 (or (entry-number i) 1))))]
           [else (define s (or (hash-ref special-letters (entry-name i) #f) (and (memq (entry-name i) '(tab line par)) " ")))
                 (when s (flush!) (write-string s out))])]
        [(group-star? i) (void)]
        [else (define before fallback) (say (group-items i)) (set! fallback before)])))
  (flush!)
  (get-output-string out))
(define (group-words bs g) (string-in bs (group-items g) 'bullets))
;; Of a \u: its letter, or #f and the first half of one that comes in two. high: that half, from the \u before.
(define (letter-of number high)
  (define n (bitwise-and number #xFFFF))
  (cond [(<= #xD800 n #xDBFF) (values #f n)]
        [(<= #xDC00 n #xDFFF) (values (if high (integer->char (+ #x10000 (* #x400 (- high #xD800)) (- n #xDC00))) #\uFFFD) #f)]
        [else (values (integer->char n) #f)]))

;; ---- the tables at the beginning --------------------------------------------------------------------

(define (fonts-of bs g page)
  (define (add-from items fonts)         ; one font, or several of them with a semicolon behind each
    (define-values (its behind)
      (let loop ([l items] [its '()])
        (cond [(null? l) (values (reverse its) '())]
              [(and (pair? (car l)) (for/first ([i (in-range (car (car l)) (cdr (car l)))] #:when (eqv? (bytes-ref bs i) 59)) i))
               => (lambda (i) (values (reverse (cons (cons (car (car l)) i) its)) (cons (cons (add1 i) (cdr (car l))) (cdr l))))]
              [else (loop (cdr l) (cons (car l) its))])))
    (define words (reverse (filter entry? its)))
    (define n (number-of words 'f))
    (define charset (number-of words 'fcharset))
    (define its-page (or (number-of words 'cpg) (and charset (code-page-of charset)) page))
    (define with-it (if n (hash-set fonts n (font n (string-trim (string-in bs its its-page)) its-page)) fonts))
    (if (and (pair? behind) (ormap entry? behind)) (add-from behind with-it) with-it))
  (define-values (groups others) (partition group? (filter (lambda (i) (not (and (entry? i) (eq? (entry-name i) 'fonttbl)))) (group-items g))))
  (define fonts (for/fold ([fonts (hasheqv)]) ([i (in-list groups)] #:unless (group-star? i)) (add-from (group-items i) fonts)))
  (if (ormap entry? others) (add-from others fonts) fonts))

;; "RRGGBB" for each, or #f for the one that the program chooses.
(define (colors-of bs g)
  (define-values (all now)
    (for/fold ([all '()] [now #f]) ([i (in-list (group-items g))])
      (cond [(and (entry? i) (memq (entry-name i) '(red green blue)))
             (define v (max 0 (min 255 (or (entry-number i) 0))))
             (values all (let ([c (or now '(0 0 0))]) (case (entry-name i) [(red) (list v (second c) (third c))] [(green) (list (first c) v (third c))] [else (list (first c) (second c) v)])))]
            [(pair? i) (for/fold ([all all] [now now]) ([b (in-bytes bs (car i) (cdr i))] #:when (eqv? b 59)) (values (cons (and now (hex now)) all) #f))]
            [else (values all now)])))
  ;; the last one, where nothing ends it
  (list->vector (reverse (if now (cons (hex now) all) all))))
(define (hex c) (string-upcase (apply string-append (map (lambda (v) (string-append (if (< v 16) "0" "") (number->string v 16))) c))))

(define no-state (state '() '() 1 #f))
;; One more word in effect.
(define (with-entry s e scope)
  (define (over all) (cond [(replaces? e) (cons e (remove-same all e))] [(> (length all) most-repeats) all] [else (cons e all)]))
  (case scope
    [(paragraph) (struct-copy state s [paragraph (over (state-paragraph s))])]
    [else (struct-copy state s [letters (over (state-letters s))])]))
;; Of a border's words and of places of tabs there can be several, and their order counts.
(define (replaces? e) (not (or (border-of (entry-name e)) (border-word? (entry-name e)) (memq (entry-name e) '(tx tb tqr tqc tqdec tldot tlmdot tlhyph tlul tlth tleq)))))
(define (remove-same all e)
  (define name (same-look (entry-name e)))
  (define (same? o) (and (eq? (same-look (entry-name o)) name) (equal? (entry-prefix o) (entry-prefix e))))
  (if (ormap same? all) (filter (lambda (o) (not (same? o))) all) all))
(define (words-over s words)
  (define-values (now _owner)
    (for/fold ([s s] [owner #f]) ([e (in-list words)])
      (define-values (scope its-owner) (scope-with (entry-name e) owner))
      (values (if (memq scope '(paragraph letters)) (with-entry s e scope) s) its-owner)))
  now)
;; What a word is about, and what the borders are about that come after it.
(define (scope-with name owner)
  (cond [(border-of name) => (lambda (o) (values o o))]
        [(and owner (border-word? name)) (values owner owner)]
        [else (values (scope-of name) owner)]))

(define (styles-of bs g page)
  (for/fold ([all (hash)]) ([i (in-list (groups-in g))])
    (define words (words-in i))
    (define (its name) (number-of words name))
    (define kind (cond [(its 'cs) 'letters] [(or (its 'ts) (its 'ds)) 'other] [else 'paragraph]))
    (define n (or (its 's) (its 'cs) (its 'ts) (its 'ds) 0))
    (define-values (own) (filter (lambda (e) (not (memq (entry-name e) '(s cs ts ds sbasedon snext additive sautoupd shidden slink sqformat spriority styrsid ssemihidden slocked sunhideused spersonal scompose sreply tsrowd)))) words))
    (define s (words-over no-state own))
    (define name (string-trim (regexp-replace #rx";.*$" (string-in bs (group-items i) page) "")))
    (hash-set all (cons kind n) (style n kind name (state-paragraph s) (state-letters s) (its 'sbasedon) (its 'snext)))))

(define (lists-of bs g fonts page)
  (for/hasheqv ([l (in-list (groups-in g))] #:when (is? l 'list))
    (define levels
      (for/list ([e (in-list (groups-in l))] [_ (in-range 9)] #:when (is? e 'listlevel))
        (define words (words-in e))
        (define s (words-over no-state (filter (lambda (w) (not (regexp-match? #rx"^(level|list)" (symbol->string (entry-name w))))) words)))
        (define its-font (hash-ref fonts (number-of (state-letters s) 'f) #f))
        (define text-group (findf (lambda (i) (is? i 'leveltext)) (groups-in e)))
        (define raw (if text-group (string-in bs (group-items text-group) (if its-font (font-page its-font) page)) ""))
        ;; its length comes first, and a semicolon behind it
        (define (code c) (let ([n (char->integer c)]) (if (<= #xF000 n #xF0FF) (- n #xF000) n)))
        (define text
          (if (string=? raw "") "" (let ([n (code (string-ref raw 0))]) (substring raw 1 (min (string-length raw) (add1 n))))))
        (list-level (or (number-of words 'levelnfcn) (number-of words 'levelnfc) 0) (or (number-of words 'levelstartat) 1) text (or (number-of words 'levelfollow) 0)
                    (state-paragraph s) (state-letters s) its-font)))
    (define id (or (number-of (reverse (words-in l)) 'listid) 0))
    (values id (a-list id levels))))
(define (overrides-of g)
  (for/fold ([all (hasheqv)]) ([o (in-list (groups-in g))] #:when (is? o 'listoverride))
    (define words (words-in o))
    (define n (number-of words 'ls))
    (define starts
      (for/hasheqv ([l (in-list (filter (lambda (i) (is? i 'lfolevel)) (groups-in o)))] [i (in-naturals)] #:when (entry-named (words-in l) 'listoverridestartat))
        (values i (or (number-of (words-in l) 'levelstartat) 1))))
    (if (and n (not (hash-ref all n #f))) (hash-set all n (override n (or (number-of words 'listid) 0) starts)) all)))

;; ---- the file ---------------------------------------------------------------------------------------

(define tables '(fonttbl colortbl stylesheet listtable listoverridetable revtbl))
;; Groups that are no text though they do not begin with \*.
(define silent
  '(info filetbl template private background generator xe tc tcn rxe bxe ixe tcf tcl nonshppict nonesttables ftnsep ftnsepc ftncn aftnsep aftnsepc aftncn pntxta pntxtb buptim comment author title
    subject keywords operator creatim revtim printim doccomm category manager company hlinkbase userprops themedata colorschememapping datastore latentstyles xmlnstbl mmathPr rsidtbl pgdsctbl
    wgrffmtfilter list listlevel leveltext levelnumbers listname liststylename listoverride lfolevel fldtype datafield objdata objclass objname objalias objsect panose falt fname keycode))
(define header-names '(header headerl headerr headerf footer footerl footerr footerf))

(define (read-rtf bs)
  (when (> (bytes-length bs) most-bytes) (refuse-file "it is too large."))
  (define l (make-lexer bs (if (regexp-match? #rx#"^\357\273\277" bs) 3 0)))
  (unless (and (eq? (next! l) 'open) (eq? (next! l) 'word) (memq (lexer-word l) '(rtf urtf))) (refuse-file "it is damaged, or it is not an RTF file."))

  ;; ---- before the text

  (define places (hasheq))
  (define fonts (hasheqv))
  (define colors (vector))
  (define styles (hash))
  (define lists (hasheqv))
  (define overrides (hasheqv))
  (define authors (vector))
  (define file-words (hasheq))
  (define page 1252)
  (define (table! name g)
    (unless (hash-ref places name #f) (set! places (hash-set places name (max 0 (sub1 (group-to g))))))
    (case name
      [(fonttbl) (set! fonts (for/fold ([all fonts]) ([(n f) (in-hash (fonts-of bs g page))]) (hash-set all n f)))]
      [(colortbl) (set! colors (colors-of bs g))]
      [(stylesheet) (set! styles (styles-of bs g page))]
      [(listtable) (set! lists (lists-of bs g fonts page))]
      [(listoverridetable) (set! overrides (overrides-of g))]
      [(revtbl) (set! authors (for/vector ([i (in-list (groups-in g))]) (string-trim (regexp-replace #rx";$" (string-in bs (group-items i) page) ""))))]))
  ;; The first word of the group whose brace was read last, and whether it begins with \*. The lexer stands behind the brace again.
  (define (peek)
    (define at (lexer-to l))
    (define-values (from) (lexer-from l))
    (define first (next! l))
    (define star? (and (eq? first 'symbol) (eqv? (lexer-number l) 42)))
    (define kind (if star? (next! l) first))
    (define word (and (eq? kind 'word) (lexer-word l)))
    (back-to! l from)
    (next! l)
    (values word star?))
  (define (skip-group!)          ; from behind its brace. -> where it ends
    (let loop ([depth 1])
      (if (zero? depth)
          (lexer-to l)
          (case (next! l) [(open) (loop (add1 depth))] [(close) (loop (sub1 depth))] [(end) (lexer-to l)] [else (loop depth)]))))
  ;; Some programs have words for the first paragraph or section before a table, or between two. They hold for the text, which begins behind the last table and the last word
  ;; for all of the file.
  (define first-state no-state)
  (define first-section '())
  (define (first-word! e)
    (define w (entry-name e))
    (case w
      [(plain) (set! first-state (struct-copy state first-state [letters '()]))]
      [(pard) (set! first-state (struct-copy state first-state [paragraph '()]))]
      [(uc) (set! first-state (struct-copy state first-state [fallback (max 0 (min 100 (or (entry-number e) 1)))]))]
      [(sectd) (set! first-section '())]
      [else (case (scope-of w)
              [(paragraph letters) (set! first-state (with-entry first-state e (scope-of w)))]
              [(section) (set! first-section (cons e (remove-same first-section e)))]
              [else (void)])]))
  (define prelude-end
    ;; end: of what is before the text for sure. waiting: words behind it that are of the text unless a table comes, the last first
    (let loop ([end (lexer-to l)] [waiting '()])
      (define (before!) (for-each first-word! (reverse waiting)) (loop (lexer-to l) '()))
      (define (go-on) (if (null? waiting) (loop (lexer-to l) '()) (loop end waiting)))
      (case (next! l)
        [(open)
         (define-values (word star?) (peek))
         (cond [(memq word tables) (table! word (tree! l)) (before!)]
               ;; a table in two encodings, of which the second is the better one
               [(eq? word 'upr)
                (define at (lexer-from l))
                (define g (tree! l))
                (define its (let ([ud (findf (lambda (i) (is? i 'ud)) (groups-in g))]) (and ud (findf (lambda (i) (memq (first-word i) tables)) (groups-in ud)))))
                (cond [its (table! (first-word its) its) (before!)] [else (back-to! l at) end])]
               [(or star? (memq word silent)) (skip-group!) (go-on)]
               [else end])]
        [(word)
         (define w (lexer-word l))
         (define e (entry w #f (lexer-number l) (lexer-from l) (lexer-to l)))
         (cond [(or (memq w '(par tab line page u cell row trowd)) (eq? (scope-of w) 'mark) (hash-ref special-letters w #f)) end]
               [(eq? w 'uc) (first-word! e) (go-on)]
               [(eq? (scope-of w) 'row) end]
               [(not (eq? (scope-of w) 'document)) (loop end (cons e waiting))]
               [else (case w [(ansicpg) (when (lexer-number l) (set! page (let ([n (lexer-number l)]) (if (memv n '(0 65001 1200)) 1252 n))))] [(mac) (set! page 10000)] [(pc) (set! page 437)] [(pca) (set! page 850)])
                     (set! file-words (hash-set file-words w (lexer-number l)))
                     (before!)])]
        [else end])))
  (back-to! l prelude-end)
  (define usual-font (hash-ref file-words 'deff 0))

  ;; ---- the text

  (define letters 0)
  (define unit-count 0)
  (define sections '())                ; the last first
  (define section-entries first-section)
  (define section-stories '())
  (define stories-open 0)

  ;; What stands between the lexer and the brace that closes the group it is in. main?: whether that is the file's text, which alone has sections.
  (define (story! start #:main? [main? #f])
    (set! stories-open (add1 stories-open))
    (when (> stories-open 20) (refuse-file "its groups are nested too deeply."))
    (define story-from (lexer-to l))
    (define units '())
    (define now start)                 ; the state
    (define owner #f)                  ; what the words of borders are about
    ;; (vector the state where it was opened, kind, data), the innermost first. kind: 'plain, 'field, 'result, or 'two for one with its text in two encodings
    (define frames '())
    (define depth 0)
    (define rows (hasheqv))            ; level -> entries, the last first
    (define row-words 0)

    ;; the unit that is being read
    (define from story-from)
    (define begin-states (list now))
    (define items '())                 ; the last first
    (define defined? #f)
    (define label #f)
    (define settles? #f)
    (define opening '())               ; its first words, the last first, and #f when something else has come
    (define note-marks '())            ; things for \chftn or the names of a comment's author, the last first: one with a note or a comment that comes next
    (define (mark! kind span) (put! kind (list span) #f) (set! note-marks (cons (car items) (if (and (pair? note-marks) (pair? (cdr items)) (eq? (car note-marks) (cadr items))) note-marks '()))))
    (define (take-marks!)              ; -> the look of the first of them, and their bytes
      (flush!)
      (define its (if (and (pair? note-marks) (pair? items) (eq? (car note-marks) (car items))) note-marks '()))
      (set! items (drop items (length its)))
      (set! note-marks '())
      (values (if (null? its) (state-letters now) (thing-look (last its))) (append-map thing-spans (reverse its))))
    (define fields-open 0)

    ;; letters that wait to be put in the paragraph
    (define string-out (open-output-string))
    (define string-look #f)
    (define byte-out (open-output-bytes))
    (define byte-page #f)
    (define high #f)
    (define (page-now)
      (define its (state-letters now))
      (define (east? prefix) (and prefix (eq? (third prefix) 'dbch)))
      ;; letters of East Asia have a font of their own, said by \dbch\af and also by \dbch\f
      (define theirs (and (east? (state-prefix now)) (for/first ([e (in-list its)] #:when (and (memq (entry-name e) '(f af)) (east? (entry-prefix e)))) (entry-number e))))
      (define f (hash-ref fonts (or theirs (number-of its 'f) usual-font) #f))
      (if f (font-page f) page))
    (define (flush-bytes!)
      (define b (get-output-bytes byte-out #t))
      (unless (zero? (bytes-length b))
        (write-string (clean (or (decode b byte-page) (refuse-file "it is written in an encoding that Rackmac does not know."))) string-out)))
    (define (flush!)
      (flush-bytes!)
      (when string-look
        (define s (get-output-string string-out))
        (unless (string=? s "")
          (set! letters (+ letters (string-length s)))
          (when (> letters most-letters) (too-long))
          (set! items (cons (words-item s string-look) items)))
        (set! string-out (open-output-string))
        (set! string-look #f)))
    (define (ready!)                   ; for letters with the look that is in effect
      (set! opening #f)
      (unless (eq? string-look (state-letters now)) (flush!) (set! string-look (state-letters now))))
    (define (put-bytes! b from to)
      (ready!)
      (define p (page-now))
      (unless (eqv? p byte-page) (flush-bytes!) (set! byte-page p))
      (write-bytes b byte-out from to))
    (define (put-string! s) (ready!) (flush-bytes!) (write-string s string-out))
    (define (clean s) (if (regexp-match? #px"[\u0000-\u001F\uFFFC\uFFFE\uFFFF]" s) (regexp-replace* #px"[\u0000-\u001F\uFFFC\uFFFE\uFFFF]" s "") s))
    (define (put! kind spans data #:look [look (state-letters now)]) (flush!) (set! opening #f) (set! items (cons (thing kind spans look data) items)))
    (define (token-span) (cons (lexer-from l) (lexer-to l)))
    (define (visible?) (not (and (pair? frames) (eq? (vector-ref (car frames) 1) 'field))))      ; between the parts of a field nothing shows

    ;; ---- groups

    (define (push! kind data)
      (set! frames (cons (vector now kind data) frames))
      (set! depth (add1 depth))
      (when (> depth deepest) (refuse-file "its groups are nested too deeply.")))
    (define (pop!)
      (define f (car frames))
      (set! frames (cdr frames))
      (set! depth (sub1 depth))
      (set! now (vector-ref f 0))
      (define data (vector-ref f 2))
      (case (vector-ref f 1)
        [(result) (set-field-after! data (lexer-from l)) (set! fields-open (sub1 fields-open)) (put! 'field-end '() data)]
        [(field)
         (set-field-to! data (lexer-to l))
         (unless (field-inside data) (put! 'hidden (list (cons (field-from data) (lexer-to l))) #f))]
        [else (void)]))

    ;; ---- the end of a paragraph, a cell or a row

    (define (level-now)
      (define its (state-paragraph now))
      (define n (number-of its 'itap))
      (cond [(and n (> n 0)) (min n 50)] [(entry-named its 'intbl) 1] [else 0]))
    (define (end-unit! end #:level [level (level-now)])
      (flush!)
      ;; braces that close here belong to what they close
      (let loop ()
        (define at (lexer-to l))
        (cond [(and (pair? frames) (eq? (next! l) 'close)) (pop!) (loop)]
              [else (back-to! l at)]))
      (flush!)
      (set! unit-count (add1 unit-count))
      (when (> unit-count most-units) (too-long))
      (define-values (its-paragraph its-letters) (values (unbox end-paragraph) (unbox end-letters)))
      (define (word-first? name) (and (list? first-words) (memq name first-words)))
      (define u (unit (sub1 unit-count) from (lexer-to l) end begin-states its-paragraph its-letters (reverse items) (hash-ref rows (max 1 level) '())
                      defined? (and (word-first? 'pard) (word-first? 'plain) #t) (positive? fields-open) (length frames) (length sections) level label settles?))
      (set! units (cons u units))
      (when (positive? fields-open) (for ([f (in-list frames)] #:when (eq? (vector-ref f 1) 'result)) (set-field-split?! (vector-ref f 2) #t)))
      (set! from (lexer-to l))
      (set! begin-states (reverse (cons now (map (lambda (f) (vector-ref f 0)) frames))))
      (set! items '())
      (set! defined? #f)
      (set! label #f)
      (set! settles? #f)
      (set! opening '())
      (set! first-words #f)
      (set! note-marks '()))
    (define first-words #f)
    (define-values (end-paragraph end-letters) (values (box '()) (box '())))
    (define (finish! end #:level [level (level-now)])
      (set-box! end-paragraph (state-paragraph now))
      (set-box! end-letters (state-letters now))
      (when (list? opening) (set! first-words opening))
      (end-unit! end #:level level))
    (define (opening-word! w)
      (when (and (list? opening) (zero? depth))
        (set! opening (cons w opening))
        (when (and (memq 'pard opening) (memq 'plain opening)) (set! first-words opening) (set! opening #f))))

    (define (end-section!)
      (set! sections (cons (section (length sections) section-entries (reverse section-stories)) sections))
      (set! section-stories '()))

    ;; ---- a group that is no plain one

    (define (open!)
      (define at (lexer-from l))
      (define-values (word star?) (peek))
      (define (skip!) (cons at (skip-group!)))
      (define (hide!) (define span (skip!)) (when (visible?) (put! 'hidden (list span) #f)))
      (define (its-story!)             ; behind its first words. -> the story, and the bytes of the whole group
        (when star? (next! l))
        (next! l)
        (define s (story! (struct-copy state no-state [fallback (state-fallback now)])))
        (values s (cons at (lexer-to l))))
      (define two? (and (pair? frames) (eq? (vector-ref (car frames) 1) 'two)))
      (case word
        [(field) (next! l) (push! 'field (field at "" #f #f #f #f))]
        [(fldinst)
         (define g (tree! l))
         (when (and (pair? frames) (eq? (vector-ref (car frames) 1) 'field))
           (set-field-instruction! (vector-ref (car frames) 2) (string-trim (string-in bs (group-items g) page (state-fallback now)))))]
        [(fldrslt)
         (cond [(and (pair? frames) (eq? (vector-ref (car frames) 1) 'field) (not (field-inside (vector-ref (car frames) 2))))
                (define f (vector-ref (car frames) 2))
                (when star? (next! l))
                (next! l)
                (set-field-inside! f (lexer-to l))
                (push! 'result f)
                (set! fields-open (add1 fields-open))
                (put! 'field-begin '() f)]
               [else (skip-group!)])]
        [(upr) (next! l) (push! 'two (box #f))]
        [(ud) (next! l) (next! l) (push! 'plain #f)]
        [(bkmkstart bkmkend)
         (define g (tree! l))
         (put! (if (eq? word 'bkmkstart) 'bookmark-start 'bookmark-end) (list (cons at (lexer-to l))) (string-trim (string-in bs (group-items g) page)))]
        [(pict) (define g (tree! l)) (put! 'picture (list (cons at (lexer-to l))) (group->picture g))]
        [(shppict)
         (define g (tree! l))
         (define its (findf (lambda (i) (is? i 'pict)) (groups-in g)))
         (put! (if its 'picture 'hidden) (list (cons at (lexer-to l))) (and its (group->picture its)))]
        [(object shp shpgrp do) (define g (tree! l)) (put! 'object (list (cons at (lexer-to l))) (object-words word g))]
        [(footnote)
         (define-values (look marks) (take-marks!))
         (define-values (s span) (its-story!))
         (put! 'note (append marks (list span)) (cons (if (regexp-match? #px#"^[{][\\\\]footnote[^{]{0,40}[\\\\]ftnalt" bs at) 'endnote 'footnote) s) #:look look)]
        [(atnid atnauthor)
         (define g (tree! l))
         (mark! 'hidden (cons at (lexer-to l)))
         (when (eq? word 'atnauthor) (set! comment-author (string-in bs (group-items g) page (state-fallback now))))]
        [(annotation)
         (define-values (look marks) (take-marks!))
         (define g (tree! l))
         (define to (lexer-to l))
         (define (its name) (let ([i (findf (lambda (i) (is? i name)) (groups-in g))]) (and i (string-trim (string-in bs (group-items i) page)))))
         (define-values (id date) (values (its 'atnref) (its 'atndate)))
         (back-to! l at)
         (next! l)
         (define-values (s _span) (its-story!))
         (put! 'comment (append marks (list (cons at to))) (list id comment-author (and date (string->number date)) s) #:look look)
         (set! comment-author "")]
        [(atrfstart atrfend)
         (define g (tree! l))
         (put! (if (eq? word 'atrfstart) 'comment-start 'comment-end) (list (cons at (lexer-to l))) (string-trim (string-in bs (group-items g) page)))]
        [(listtext pntext) (set! label (skip!))]
        [(pn) (define g (tree! l)) (set! now (with-entry now (entry 'pn #f g at (lexer-to l)) 'paragraph))]
        [(nesttableprops)
         (define g (tree! l))
         (define words (words-in g))
         (define level (max 2 (level-now)))
         (set! rows (hash-set rows level (reverse (filter (lambda (e) (not (memq (entry-name e) '(nesttableprops nestrow)))) words))))
         (when (entry-named words 'nestrow) (finish! 'nested-row #:level level))]
        [(header headerl headerr headerf footer footerl footerr footerf)
         (define-values (s span) (its-story!))
         (cond [main? (set! settles? #t) (set! section-stories (cons (list word span s) (filter (lambda (o) (not (eq? (first o) word))) section-stories)))]
               [else (put! 'hidden (list span) #f)])]
        [(fonttbl colortbl stylesheet listtable listoverridetable revtbl) (table! word (tree! l))]
        [else
         (cond [(memq word silent) (hide!)]
               [star? (hide!)]
               [(and two? (not (unbox (vector-ref (car frames) 2)))) (set-box! (vector-ref (car frames) 2) #t) (skip-group!)]      ; what stands in it again with \ud
               [else (push! 'plain #f)])]))
    (define comment-author "")

    ;; ---- one word

    (define (skip-fallback! count)     ; what stands behind a \u for programs that cannot read it
      (let loop ([left count])
        (when (positive? left)
          (define at (lexer-to l))
          (case (next! l)
            [(text) (define size (- (lexer-to l) (lexer-from l)))
                    (cond [(> size left) (back-to! l (+ (lexer-from l) left))] [else (loop (- left size))])]
            [(hex symbol word binary) (loop (sub1 left))]
            [else (back-to! l at)]))))
    (define (word!)
      (define-values (w n span) (values (lexer-word l) (lexer-number l) (token-span)))
      (define (its-entry [prefix #f]) (entry w prefix n (car span) (cdr span)))
      (define (prefixed! i v) (set! now (struct-copy state now [prefix (let ([p (or (state-prefix now) '(#f #f #f))]) (append (take p i) (list v) (drop p (add1 i))))])))
      (case w
        [(par) (finish! 'paragraph)]
        [(sect) (cond [main? (finish! 'section) (end-section!)] [else (finish! 'paragraph)])]
        [(cell) (finish! 'cell #:level 1)]
        [(nestcell) (finish! 'nested-cell #:level (max 2 (level-now)))]
        [(row) (finish! 'row #:level 1)]
        [(nestrow) (finish! 'nested-row #:level (max 2 (level-now)))]
        [(plain) (opening-word! w) (set! owner #f) (set! now (struct-copy state now [letters '()] [prefix #f]))]
        [(pard) (opening-word! w) (set! owner #f) (set! now (struct-copy state now [paragraph '()]))]
        ;; Word says these again behind each field, in a header too, where they are of no section
        [(sectd) (when main? (set! settles? #t) (set! section-entries '()))]
        [(trowd) (set! rows (hash-set rows 1 '())) (set! row-words 0) (when (and (null? items) (not string-look)) (set! defined? #t))]
        [(tab) (when (visible?) (put! 'tab (list span) #f))]
        [(line) (when (visible?) (put! 'line (list span) #f))]
        [(page) (put! 'page (list span) #f)]
        [(column) (put! 'column (list span) #f)]
        [(u) (define-values (c rest) (letter-of (or n 0) high))
             (when (and c (visible?)) (put-string! (clean (string (if (<= #xF000 (char->integer c) #xF0FF) (sign c) c)))))
             (set! high rest)
             (skip-fallback! (state-fallback now))]
        [(uc) (set! now (struct-copy state now [fallback (max 0 (min 100 (or n 1)))]))]
        [(ltrch rtlch) (prefixed! 0 w)]
        [(fcs) (prefixed! 1 n)]
        [(loch hich dbch) (prefixed! 2 w)]
        [(chftn chatn) (mark! 'note-number span)]
        [(chpgn) (put! 'page-number (list span) #f)]
        [else
         (cond
           [(hash-ref special-letters w #f) => (lambda (s) (when (visible?) (put-string! s)))]
           [else
            (define-values (scope its-owner) (scope-with w owner))
            (set! owner its-owner)
            (case scope
              [(paragraph letters)
               (opening-word! w)
               (when (visible?) (set! now (with-entry now (its-entry (and (eq? scope 'letters) (state-prefix now))) scope)))]
              [(row) (set! row-words (add1 row-words))
                     (when (< row-words most-row-words) (set! rows (hash-update rows 1 (lambda (l) (cons (its-entry) l)) '())))]
              [(section) (when main? (set! settles? #t) (set! section-entries (let ([e (its-entry)]) (cons e (if (replaces? e) (remove-same section-entries e) section-entries)))))]
              [else
               (when (and (eq? scope 'document) (not (hash-has-key? file-words w))) (set! file-words (hash-set file-words w n)))
               (put! 'hidden (list span) #f)])])]))
    ;; a letter of a font of signs is in a place of its own only for such a font
    (define (sign c) (if (eq? (page-now) 'symbol) c (integer->char (- (char->integer c) #xF000))))

    (let loop ()
      (case (next! l)
        [(open) (open!) (loop)]
        [(close) (cond [(pair? frames) (flush!) (pop!) (loop)] [else (void)])]
        [(end) (void)]
        [(word) (word!) (loop)]
        [(text)
         (when (visible?)
           (define-values (from to) (values (lexer-from l) (lexer-to l)))
           ;; a tab as it is is one too
           (let put ([at from])
             (define tab (for/first ([i (in-range at to)] #:when (eqv? (bytes-ref bs i) 9)) i))
             (when (< at (or tab to)) (put-bytes! bs at (or tab to)))
             (when tab (put! 'tab (list (cons tab (add1 tab))) #f) (put (add1 tab)))))
         (loop)]
        [(hex) (when (visible?) (put-bytes! (bytes (lexer-number l)) 0 1)) (loop)]
        [(symbol)
         (case (integer->char (lexer-number l))
           [(#\newline #\return) (when (and (eqv? (lexer-number l) 13) (< (lexer-to l) (bytes-length bs)) (eqv? (bytes-ref bs (lexer-to l)) 10)) (back-to! l (add1 (lexer-to l))))
                                 (finish! 'paragraph)]
           [(#\\ #\{ #\}) (when (visible?) (put-bytes! (bytes (lexer-number l)) 0 1))]
           [(#\~) (put-string! "\u00A0")]
           [(#\_) (put-string! "\u2011")]
           [(#\-) (put-string! "\u00AD")]
           [(#\tab) (put! 'tab (list (token-span)) #f)]
           [else (void)])
         (loop)]
        [else (loop)]))
    ;; what stands behind the last end of a paragraph is one more when it shows something
    (flush!)
    (define end (if (eq? (lexer-from l) (lexer-to l)) (lexer-to l) (lexer-from l)))
    (define shows? (ormap (lambda (i) (or (words-item? i) (not (memq (thing-kind i) '(hidden note-number bookmark-start bookmark-end comment-start comment-end field-end))))) items))
    (define end-at (lexer-to l))
    (when (or shows? (and (null? units) main?))
      (set! frames '())
      (set! fields-open 0)
      (back-to! l end)
      (finish! 'text)
      (back-to! l end-at))
    (set! stories-open (sub1 stories-open))
    (define all (reverse units))
    (story all story-from from end begin-states))

  (define (group->picture g)
    (define words (reverse (words-in g)))
    (define kind (for/or ([w (in-list '(pngblip jpegblip emfblip wmetafile dibitmap wbitmap macpict pmmetafile))]) (and (entry-named words w) w)))
    (picture-of bs g kind words))
  (define (object-words word g)
    ;; a picture of the object, where it has one that can be shown
    (define result (let look ([g g] [depth 0])
                     (and (< depth 6) (for/or ([i (in-list (groups-in g))]) (cond [(is? i 'pict) (let ([p (group->picture i)]) (and (second p) p))] [else (look i (add1 depth))])))))
    (list word result))

  (define text (story! first-state #:main? #t))
  (define all-sections (reverse (cons (section (length sections) section-entries (reverse section-stories)) sections)))
  (rtf bs prelude-end places fonts colors styles lists overrides authors file-words text all-sections (or (hash-has-key? file-words 'cocoartf) (hash-has-key? file-words 'cocoasubrtf))))

;; ---- pictures ---------------------------------------------------------------------------------------

;; (list kind bytes-or-#f width height words): what format it is in, the picture as a file of its own where Rackmac can show it, and its size in twips, #f for none.
(define (picture-of bs g kind words)
  (define data
    (or (for/first ([i (in-list (group-items g))] #:when (and (entry? i) (eq? (entry-name i) 'bin))) #f)
        (and (memq kind '(pngblip jpegblip dibitmap wmetafile emfblip)) (binary-in bs g))
        (and (memq kind '(pngblip jpegblip dibitmap wmetafile emfblip)) (unhex bs (filter pair? (group-items g))))))
  (define file
    (and data
         (case kind
           [(pngblip) (and (regexp-match? #rx#"^\211PNG" data) data)]
           [(jpegblip) (and (regexp-match? #rx#"^\377\330" data) data)]
           [(dibitmap) (dib->bmp data)]
           [else (or (and (eq? kind 'wmetafile) (wmf->bmp data)) (and (looks-like-drawing? data) data))])))
  (define (size goal scale raw)
    (define g (number-of words goal))
    (define s (or (number-of words scale) 100))
    (define r (number-of words raw))
    ;; a metafile's own size is in hundredths of a millimetre, that of others in pixels
    (define plain (cond [(and g (positive? g)) g] [(and r (positive? r)) (if (memq kind '(wmetafile emfblip)) (* r 1440/2540) (* r 15))] [else #f]))
    (and plain (positive? s) (min 31680 (round (* plain s 1/100)))))
  (list kind file (size 'picwgoal 'picscalex 'picw) (size 'pichgoal 'picscaley 'pich) (picture-says bs g)))
(define (picture-says bs g)          ; what it shows, in words
  (define props (findf (lambda (i) (is? i 'picprop)) (groups-in g)))
  (for/or ([p (in-list (if props (groups-in props) '()))])
    (define-values (name value) (values (findf (lambda (i) (is? i 'sn)) (groups-in p)) (findf (lambda (i) (is? i 'sv)) (groups-in p))))
    (and name value (string=? (string-trim (string-in bs (group-items name) 1252)) "wzDescription") (string-in bs (group-items value) 1252))))
(define (binary-in bs g)
  (define l (make-lexer bs (group-from g) (group-to g)))
  (let loop () (case (next! l) [(end) #f] [(binary) (subbytes bs (lexer-data l) (lexer-to l))] [else (loop)])))
(define (unhex bs spans)
  (define out (make-bytes (quotient (add1 (for/sum ([s (in-list spans)]) (- (cdr s) (car s)))) 2)))
  (define (digit b) (cond [(<= 48 b 57) (- b 48)] [(<= 97 b 102) (- b 87)] [(<= 65 b 70) (- b 55)] [else #f]))
  (define-values (n _half)
    (for*/fold ([n 0] [half #f]) ([s (in-list spans)] [b (in-bytes bs (car s) (cdr s))])
      (define d (digit b))
      (cond [(not d) (values n half)] [half (bytes-set! out n (+ (* 16 half) d)) (values (add1 n) #f)] [else (values n d)])))
  (and (positive? n) (subbytes out 0 n)))
;; A bitmap without the head that a file of its own has.
(define (dib->bmp d [from 0] [to (bytes-length d)])
  (define size (- to from))
  (define (int at bytes [signed? #f]) (integer-bytes->integer d signed? #f (+ from at) (+ from at bytes)))
  (and (> size 40)
       (let* ([head (int 0 4)] [bits (int 14 2)] [method (int 16 4)] [used (int 32 4)])
         (and (<= 40 head 124) (< head size) (memv bits '(1 4 8 16 24 32)) (<= used 256)
              (let ([offset (+ 14 head (if (and (= method 3) (= head 40)) 12 0) (* 4 (if (<= bits 8) (if (zero? used) (expt 2 bits) used) used)))])
                (and (<= offset (+ 14 size))
                     (bytes-append #"BM" (integer->integer-bytes (+ 14 size) 4 #f #f) #"\0\0\0\0" (integer->integer-bytes offset 4 #f #f) (subbytes d from to))))))))
;; WordPad puts each picture in a metafile that does nothing but paint one bitmap. That one is given as a bitmap, which other programs can read too.
(define (wmf->bmp d)
  (define end (bytes-length d))
  (define (int at size) (integer-bytes->integer d #f #f at (+ at size)))
  (define start (if (and (> end 40) (= (int 0 4) #x9AC6CDD7)) 40 18))
  (define paints
    (let loop ([at start] [found '()])
      (cond [(> (+ at 6) end) found]
            [else
             (define size (* 2 (int at 4)))
             (define what (int (+ at 4) 2))
             (cond [(or (< size 6) (> (+ at size) end) (zero? what)) found]
                   [(memv what '(#x0F43 #x0B41 #x0940 #x0922)) (loop (+ at size) (cons (list what at size) found))]
                   ;; what draws anything else
                   [(memv what '(#x0418 #x041B #x0325 #x0324 #x0538 #x061C #x0817 #x081A #x0830 #x0213 #x0521 #x0A32 #x0548)) (loop (+ at size) (list* #f #f found))]
                   [else (loop (+ at size) found)])])))
  (and (= (length paints) 1) (car paints)
       (let* ([p (car paints)] [head (case (car p) [(#x0F43) 28] [(#x0B41) 26] [else #f])])
         (and head (< (+ (cadr p) head) (+ (cadr p) (caddr p))) (dib->bmp d (+ (cadr p) head) (+ (cadr p) (caddr p)))))))
