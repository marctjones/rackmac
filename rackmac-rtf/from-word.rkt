#lang racket/base
;; A .docx document that as-word.rkt made of an RTF file, back into that file after it was changed (docs/RTF.md).
;;
;; The file is read again as as-word.rkt read it, and each paragraph of the document is compared with what the file gave. One that shows the same stays the very bytes that it
;; was. One that differs is written anew: the file's own words for its look, known here or not, but for those that say something else now, and in it the file's own bytes
;; for all that is no letter, such as pictures, fields and notes. As words in RTF hold until others come, a paragraph that stays gets the state back that it began in where
;; its neighbour before it was written anew (`assembled`). What is new in the tables of fonts, colours and lists goes to their ends.
;; What an RTF file cannot keep, or what is not written yet, is refused in a sentence. Last the new file is read, and it must show what the document shows.
(require file/sha1 racket/contract/base racket/list racket/string
         (only-in "../rackmac-docx/model.rkt" open-docx) (only-in "../rackmac-docx/numbering.rkt" label-text make-numbering) (only-in "../rackmac-docx/objects.rkt" picture-in) (only-in "../rackmac-docx/languages.rkt" language-number) "../rackmac-docx/made-of.rkt"
         (only-in "../rackmac-docx/package.rkt" package-ref package-set package-xdoc read-package resolve-target) (only-in "../rackmac-docx/sections.rkt" docx-pages page-bottom page-height page-left page-right page-top page-width)
         "../rackmac-docx/sameness.rkt" "../rackmac-docx/xml.rkt" "as-word.rkt" "blocks.rkt" "lex.rkt" "looks.rkt" "raw.rkt" "read.rkt" "tables.rkt" "wanted.rkt" "words.rkt")
(provide (contract-out
          ;; The .rtf with what was changed: its own bytes when nothing was. exn:fail:user says why it cannot be written.
          [word->rtf (-> bytes? bytes?)]))

(define (cannot why) (raise-user-error (string-append "This change cannot be saved in an .rtf file: " why ".")))

(define (word->rtf bytes)
  (define word (read-package bytes))
  (define original (or (original-in word 'rtf) (raise-user-error "This document was not read from an .rtf file.")))
  (define base (made-of original))
  (cond [(equal? word (made-package base)) original]
        [else (define new (written original base word))
              (unless (bytes=? new original) (check-same word new))
              new]))

;; A document is written again after each pause in typing, for the copy that a crash leaves, and its original stays the same. So the last one is kept as it was read.
(define last-read (cons #f #f))         ; (cons original made)
(define (made-of original)
  (define kept last-read)
  (cond [(equal? (car kept) original) (cdr kept)]
        [else (define its (make original))
              (set! last-read (cons original its))
              its]))

;; ---- what is written ---------------------------------------------------------------------------------

;; A piece of a text is bytes, or a unit of the file that stays. label: what its number is now where that changed, or #f. more: what comes behind it.
(struct kept (unit label more))

;; What the words of a file are for each part of a look: when that changes, these go.
(define letters-names
  (hasheq 'font '(f af) 'size '(fs) 'bold '(b) 'italic '(i) 'caps '(caps) 'small-caps '(scaps) 'strike '(strike striked) 'hidden '(v) 'color '(cf) 'fill '(highlight chcbpat chcfpat chshdng cb)
          'underline '(ul uld uldb ulnone ulw ulth uldash uldashd uldashdd ulhwave ulldash ulthd ulthdash ulthdashd ulthdashdd ulthldash ululdbwave ulwave) 'position '(super sub nosupersub up dn)
          'language '(lang langnp noproof) 'inserted '(revised revauth revdttm) 'deleted '(deleted revauthdel revdttmdel)))
(define paragraph-names
  (hasheq 'align '(ql qr qc qj qd qk qt) 'left '(li lin culi) 'right '(ri rin curi) 'first '(fi cufi) 'before '(sb sbauto lisb) 'after '(sa saauto lisa) 'line '(sl slmult) 'contextual '(contextualspace)
          'shading '(cbpat cfpat shading bghoriz bgvert bgfdiag bgbdiag bgcross bgdcross bgdkhoriz bgdkvert bgdkfdiag bgdkbdiag bgdkcross bgdkdcross) 'borders '()
          'tabs '(tx tb tqr tqc tqdec tldot tlmdot tlhyph tlul tlth tleq) 'outline '(outlinelevel) 'page-before '(pagebb) 'keep-next '(keepn) 'keep-lines '(keep)))
;; Entries without those for these parts of a look. Those for letters that run from the right stay: they are of their own kind.
(define (without-parts entries parts names)
  (define gone (for*/hasheq ([p (in-list parts)] [n (in-list (hash-ref names p '()))]) (values n #t)))
  (define no-borders? (memq 'borders parts))
  (define own? (lambda (e) (let ([p (entry-prefix e)]) (and p (or (eq? (first p) 'rtlch) (eqv? (second p) 1)) (memq (entry-name e) '(af))))))
  (filter (lambda (e) (or (own? e) (not (or (hash-ref gone (entry-name e) #f) (and no-borders? (or (border-of (entry-name e)) (border-word? (entry-name e)))))))) entries))
(define (differing a b) (for/list ([(k v) (in-hash a)] #:unless (equal? v (hash-ref b k #f))) k))
(define (in-order keys all) (filter (lambda (k) (memq k keys)) all))

(define (all-named e name) (append* (for/list ([k (in-list (x-elements e))]) (if (eq? (x-name k) name) (list k) (all-named k name)))))
(define (digits n) (number->string n))

(define (written bs base document)
  (define r (made-file base))
  (define its-parts (made-parts base))
  (define looks (made-looks base))
  (define-values (units things rows cells) (values (parts-units its-parts) (parts-things its-parts) (parts-rows its-parts) (parts-cells its-parts)))
  (define-values (was is) (values (side-of r (made-package base) cannot) (side-of r document cannot)))
  (define t (tables-of r))
  (define (raw from to) (subbytes bs from to))
  (define (raw-spans thing) (apply bytes-append (for/list ([s (in-list (thing-spans thing))]) (raw (car s) (cdr s)))))

  ;; ---- what the file has already

  (define next-unit (make-hasheq))     ; in its story
  (for ([s (in-hash-keys (parts-blocks its-parts))])
    (define all (story-units s))
    (for ([a (in-list all)] [b (in-list (if (null? all) '() (cdr all)))]) (hash-set! next-unit a b)))
  (define old-paragraphs (make-hasheqv))         ; unit's number -> (cons side w:p)
  (define old-rows (make-hasheqv))               ; row's number -> (cons w:tbl w:tr)
  (define old-cells (make-hasheqv))
  (define old-elements (make-hasheqv))           ; thing's number -> element
  (define old-glued (make-hash))
  (define old-labels (make-hasheqv))
  (define pn-of (make-hash))                     ; (cons numId level) -> the bytes of a \pn
  (define (labels-in s)                          ; w:p -> its label, or #f, as they come one after the other
    (define-values (its-numbering next-label!) (make-numbering (side-numbering s) (side-styles-root s)))
    (lambda (p)
      (define-values (num level) (its-numbering (kid p 'w:pPr)))
      (define l (and num (next-label! num level)))
      (and l (label-text l))))
  (define (look-things! e) (for ([k (in-list (x-elements e))]) (let ([n (int (x-attr k 'rtf:n))]) (when n (hash-set! old-elements n k))) (look-things! k)))
  (define (look! kids s label-of)
    (for ([k (in-list kids)] #:when (x? k))
      (define n (int (x-attr k 'rtf:n)))
      (case (x-name k)
        [(w:p)
         (define label (label-of k))
         (when n
           (hash-set! old-paragraphs n (cons s k))
           (hash-set! old-labels n label)
           (define numbering (kid (kid k 'w:pPr) 'w:numPr))
           (define pn (entry-named (unit-paragraph (hash-ref units n)) 'pn))
           (when (and pn numbering) (hash-ref! pn-of (cons (val numbering 'w:numId) (or (int (val numbering 'w:ilvl)) 0)) (raw (entry-from pn) (entry-to pn))))
           (look-things! k))]
        [(w:tbl) (for ([w (in-list (x-kids-named k 'w:tr))])
                   (when (int (x-attr w 'rtf:n)) (hash-set! old-rows (int (x-attr w 'rtf:n)) (cons k w)))
                   (for ([c (in-list (x-kids-named w 'w:tc))])
                     (when (int (x-attr c 'rtf:n)) (hash-set! old-cells (int (x-attr c 'rtf:n)) c))
                     (look! (x-kids c) s label-of)))]
        [(w:sdt) (when (x-attr k 'rtf:glued) (hash-set! old-glued (x-attr k 'rtf:glued) k)) (look! (x-kids (or (kid k 'w:sdtContent) k)) s label-of)]
        [else (void)])))
  (define (body-of s) (x-kids (kid (side-root s) 'w:body)))
  (define (sections-of s) (all-named (kid (side-root s) 'w:body) 'w:sectPr))
  (define (references e) (filter (lambda (k) (named? k 'w:headerReference 'w:footerReference)) (x-elements e)))
  (define (part-of s reference) (string-append "word/" (hash-ref (side-links s) (x-attr reference 'r:id "") "")))
  (look! (body-of was) was (labels-in was))
  (for* ([notes (in-list (list (side-footnotes was) (side-endnotes was)))] [n (in-hash-values notes)]) (look! (x-kids n) was (labels-in was)))
  (define old-sections (list->vector (sections-of was)))
  (for* ([e (in-vector old-sections)] [f (in-list (references e))]) (look! (x-kids (root-at was (x-attr f 'r:id ""))) (story-side was (part-of was f)) (labels-in was)))
  (define wanted-before (make-hasheqv))
  (define (before n) (hash-ref! wanted-before n (lambda () (let ([p (hash-ref old-paragraphs n #f)]) (and p (wanted-in (car p) (cdr p)))))))
  (for ([(id e) (in-hash (side-styles was))])
    (define now (style-named is id))
    (when (and now (not (equal? now e))) (cannot "what a style looks like cannot be changed there")))

  ;; ---- letters

  (define (letters-word key v)
    (case key
      [(font) (word 'f (font-number! t v))] [(size) (word 'fs v)]
      [(bold) (word 'b)] [(italic) (word 'i)] [(caps) (word 'caps)] [(small-caps) (word 'scaps)] [(strike) (word 'strike)] [(hidden) (word 'v)] [(underline) (word 'ul)]
      [(color) (word 'cf (color-number! t v))]
      [(fill) (let ([n (color-number! t v)]) (bytes-append (word 'highlight n) (word 'cb n)))]       ; Word and WordPad know the one, TextEdit the other
      [(position) (word (if (equal? v "superscript") 'super 'sub))]
      [(language) (if (equal? v "zxx") (bytes-append (word 'lang 1024) (word 'noproof)) (word 'lang (language-number v)))]
      [(inserted) (bytes-append (word 'revised) (word 'revauth (author-number! t (first v))) (word 'revdttm (date->stamp (second v))))]
      [else (bytes-append (word 'deleted) (word 'revauthdel (author-number! t (first v))) (word 'revdttmdel (date->stamp (second v))))]))
  (define letters-order '(font size bold italic caps small-caps strike hidden underline color fill position language inserted deleted))
  (define plain-look (letters-look r '()))
  (define (known-language? v) (and v (or (equal? v "zxx") (language-number v)) #t))
  (define looks-written (make-hash))
  ;; The words for a look, behind a \plain. n: the number of the file's own look that it was, or #f.
  (define (letters n look)
    (hash-ref! looks-written (cons n look)
               (lambda ()
                 (define entries (hash-ref looks n '()))
                 (define differs (differing look (letters-look r entries)))
                 ;; the file keeps the language that it has where it is none that is known here
                 (define changed (if (known-language? (hash-ref look 'language #f)) differs (remq 'language differs)))
                 (define left (without-parts entries changed letters-names))
                 (apply bytes-append (entries->bytes bs left)
                        (for/list ([k (in-list (in-order changed letters-order))] #:unless (equal? (hash-ref look k) (hash-ref plain-look k))) (letters-word k (hash-ref look k)))))))

  ;; ---- styles and lists

  (define new-styles (make-hash))      ; id -> number
  (define next-style (add1 (for/fold ([m 0]) ([k (in-hash-keys (rtf-styles r))]) (max m (cdr k)))))
  (define (style-number id)            ; or #f
    (define m (and id (regexp-match #px"^s(\\d+)$" id)))
    (define n (and m (int (second m))))
    (cond [(not id) #f]
          [(and n (hash-ref (rtf-styles r) (cons 'paragraph n) #f)) n]
          [(or (equal? id "s0") (not (style-named is id))) #f]
          [else
           (or (hash-ref new-styles id #f)
               (let ([number next-style])
                 (set! next-style (add1 next-style))
                 (hash-set! new-styles id number)
                 (define e (style-named is id))
                 (define-values (paragraph its-letters) (style-wanted is id))
                 (define (other name) (or (style-number (val e name)) 0))
                 (add-to! t 'stylesheet
                          (bytes-append #"{" (word 's number) (paragraph-words paragraph usual-paragraph) (letters #f (hash-remove its-letters 'language)) (word 'sbasedon (other 'w:basedOn))
                                        (word 'snext (if (val e 'w:next) (other 'w:next) number)) #" " (letters->bytes (string-replace (or (val e 'w:name) id) ";" "")) #";}"))
                 number))]))

  (define (paragraph-words look base)  ; what is another than in `base`
    (define usual usual-paragraph)
    (define changed (differing look base))
    (define (tab-word tab)
      (bytes-append (case (second tab) [("right") #"\\tqr"] [("center") #"\\tqc"] [("decimal") #"\\tqdec"] [else #""])
                    (case (third tab) [("dot") #"\\tldot"] [("hyphen") #"\\tlhyph"] [("underscore" "heavy") #"\\tlul"] [else #""]) (word (if (equal? (second tab) "bar") 'tb 'tx) (first tab))))
    (define (border b)
      (bytes-append (word (case (first b) [(top) 'brdrt] [(left) 'brdrl] [(bottom) 'brdrb] [(right) 'brdrr] [else 'brdrbtw])) (border-words (second b) (third b) (fourth b)) (word 'brsp (* 20 (fifth b)))))
    (apply bytes-append
           (for/list ([k (in-list (in-order changed '(align left right first before after line contextual shading borders tabs outline page-before keep-next keep-lines)))]
                      #:unless (equal? (hash-ref look k) (hash-ref usual k)))
             (define v (hash-ref look k))
             (case k
               [(align) (word (case v [("center") 'qc] [("right") 'qr] [("both") 'qj] [else 'ql]))]
               [(left) (bytes-append (word 'li v) (word 'lin v))] [(right) (bytes-append (word 'ri v) (word 'rin v))] [(first) (word 'fi v)] [(before) (word 'sb v)] [(after) (word 'sa v)]
               [(line) (case (second v) [("exact") (bytes-append (word 'sl (- (first v))) (word 'slmult 0))] [("atLeast") (bytes-append (word 'sl (first v)) (word 'slmult 0))] [else (bytes-append (word 'sl (first v)) (word 'slmult 1))])]
               [(contextual) (word 'contextualspace)] [(shading) (word 'cbpat (color-number! t v))] [(borders) (apply bytes-append (map border v))] [(tabs) (apply bytes-append (map tab-word v))]
               [(outline) (word 'outlinelevel v)] [(page-before) (word 'pagebb)] [(keep-next) (word 'keepn)] [else (word 'keep)]))))
  (define (border-words style eighths color)
    (bytes-append (word (case style [("double") 'brdrdb] [("dotted") 'brdrdot] [("dashed" "dashSmallGap") 'brdrdash] [("thick") 'brdrth] [else 'brdrs])) (word 'brdrw (round (* 5/2 eighths)))
                  (if color (word 'brdrcf (color-number! t color)) #"")))

  (define (by-id e name attribute) (for/hash ([k (in-list (if e (x-kids-named e name) '()))]) (values (x-attr k attribute) k)))
  (define-values (old-nums nums) (values (by-id (side-numbering was) 'w:num 'w:numId) (by-id (side-numbering is) 'w:num 'w:numId)))
  (define-values (old-abstracts abstracts) (values (by-id (side-numbering was) 'w:abstractNum 'w:abstractNumId) (by-id (side-numbering is) 'w:abstractNum 'w:abstractNumId)))
  (define (same-abstract? id) (and id (hash-ref old-abstracts id #f) (equal? (hash-ref old-abstracts id) (hash-ref abstracts id #f))))
  (define (same-list? id) (and (hash-ref old-nums id #f) (equal? (hash-ref old-nums id) (hash-ref nums id #f)) (same-abstract? (val (hash-ref nums id) 'w:abstractNumId))))
  (define next-ls (add1 (for/fold ([m 0]) ([k (in-hash-keys (rtf-overrides r))]) (max m k))))
  (define new-lists (make-hash))       ; numId -> its \ls
  (define list-ids (make-hash))        ; w:abstractNumId -> \listid
  (for ([(id n) (in-hash old-nums)])
    (define o (hash-ref (rtf-overrides r) (int id) #f))
    (define abstract (val n 'w:abstractNumId))
    (when (and o (same-abstract? abstract)) (hash-ref! list-ids abstract (override-list-id o))))
  (define (list-words number)
    (define-values (id level) (values (car number) (cdr number)))
    (cond [(and (same-list? id) (hash-ref (rtf-overrides r) (int id) #f)) (bytes-append (word 'ls (int id)) (word 'ilvl level))]
          [(and (same-list? id) (hash-ref pn-of number #f)) => values]
          [else (bytes-append (word 'ls (hash-ref! new-lists id (lambda () (new-list! id)))) (word 'ilvl level))]))
  (define (new-list! id)
    (define n (hash-ref nums id #f))
    (define abstract (and n (val n 'w:abstractNumId)))
    (define a (and abstract (hash-ref abstracts abstract #f)))
    (unless a (cannot "a list has no definition"))
    (define list-id (hash-ref! list-ids abstract (lambda () (new-list-definition! a))))
    (define ls next-ls)
    (set! next-ls (add1 ls))
    (define starts (for*/hasheqv ([o (in-list (x-kids-named n 'w:lvlOverride))] [s (in-value (int (val o 'w:startOverride)))] #:when s) (values (or (int (x-attr o 'w:ilvl)) 0) s)))
    (define last-level (for/fold ([m -1]) ([k (in-hash-keys starts)]) (max m k)))
    (add-to! t 'listoverridetable
             (bytes-append #"{\\listoverride" (word 'listid list-id) (word 'listoverridecount (add1 last-level))
                           (apply bytes-append (for/list ([i (in-range (add1 last-level))]) (let ([s (hash-ref starts i #f)]) (if s (bytes-append #"{\\lfolevel\\listoverridestartat" (word 'levelstartat s) #"}") #"{\\lfolevel}"))))
                           (word 'ls ls) #"}"))
    ls)
  (define next-list-id (add1 (for/fold ([m 1000]) ([k (in-hash-keys (rtf-lists r))]) (max m (if (< (abs k) 2000000000) (abs k) 0)))))
  (define (new-list-definition! a)
    (define id next-list-id)
    (set! next-list-id (add1 id))
    (define levels (for/list ([i (in-range 9)]) (for/first ([l (in-list (x-kids-named a 'w:lvl))] #:when (equal? (x-attr l 'w:ilvl) (digits i))) l)))
    (add-to! t 'listtable (bytes-append #"{\\list" (word 'listtemplateid id) #"\\listhybrid" (apply bytes-append (map level-bytes levels)) #"{\\listname ;}" (word 'listid id) #"}"))
    id)
  (define (hex n) (string->bytes/latin-1 (string-append "\\'" (if (< n 16) "0" "") (number->string n 16))))
  (define (level-bytes l)
    (define kind
      (case (val l 'w:numFmt)
        [("upperRoman") 1] [("lowerRoman") 2] [("upperLetter") 3] [("lowerLetter") 4] [("ordinal") 5] [("decimalZero") 22] [("bullet") 23] [("none") 255] [("decimal" #f) 0]
        [else (cannot "a list counts in a way that is only in .docx files")]))
    (define shape (regexp-match* #px"%[1-9]|[^%]|%" (or (val l 'w:lvlText) "")))
    (define (place? s) (= (string-length s) 2))
    (define look (paragraph-of-level l))
    (bytes-append #"{\\listlevel" (word 'levelnfc kind) (word 'levelnfcn kind) #"\\leveljc0\\leveljcn0" (word 'levelfollow (case (val l 'w:suff) [("space") 1] [("nothing") 2] [else 0]))
                  (word 'levelstartat (or (int (val l 'w:start)) 1)) #"\\levelspace0\\levelindent0{\\leveltext" (hex (length shape))
                  (apply bytes-append (for/list ([s (in-list shape)]) (if (place? s) (hex (- (char->integer (string-ref s 1)) 49)) (letters->bytes s)))) #";}{\\levelnumbers"
                  (apply bytes-append (for/list ([s (in-list shape)] [i (in-naturals 1)] #:when (place? s)) (hex i))) #";}" (word 'fi (hash-ref look 'first)) (word 'li (hash-ref look 'left)) (word 'lin (hash-ref look 'left)) #"}"))
  (define (paragraph-of-level l)
    (define ind (kid (kid l 'w:pPr) 'w:ind))
    (define (its name) (and ind (int (x-attr ind name))))
    (hasheq 'left (or (its 'w:left) (its 'w:start) 0) 'first (cond [(its 'w:hanging) => -] [else (or (its 'w:firstLine) 0)])))

  ;; ---- a paragraph

  (define used (make-hasheqv))         ; units that are written already, by their numbers
  (define section-now #f)              ; the number of the file's section that is being written while it is as it was, or #f

  (define (paragraph-start w level)    ; from \pard to where its letters begin, without what these look like
    (define u (and (wanted-source w) (hash-ref units (wanted-source w) #f)))
    (define number (style-number (wanted-style w)))
    (define same-style? (and u (eqv? (number-of (unit-paragraph u) 's) number)))
    (define of-style (and number (hash-ref (rtf-styles r) (cons 'paragraph number) #f)))
    (define entries
      (filter (lambda (e) (not (memq (entry-name e) '(s intbl itap ls ilvl pn))))
              (cond [same-style? (unit-paragraph u)] [of-style (style-paragraph of-style)] [else '()])))
    (define base (paragraph-look r entries))
    (define look (wanted-look w))
    (define left (without-parts entries (differing look base) paragraph-names))
    (bytes-append #"\\pard" (if number (word 's number) #"") (entries->bytes bs left) (paragraph-words look base) (if (wanted-number w) (list-words (wanted-number w)) #"")
                  (cond [(= level 0) #""] [(= level 1) #"\\intbl"] [else (bytes-append #"\\intbl" (word 'itap level))])))

  (define (paragraph-bytes w s level end label)
    (define items (wanted-items w))
    ;; the look that its letters begin with holds for all of it, and others stand in braces
    (define usual
      (or (for/first ([i (in-list items)] #:when (or (eq? (car i) 'text) (and (eq? (car i) 'thing) (fifth i)))) (if (eq? (car i) 'text) (letters (third i) (fourth i)) (letters (fourth i) (fifth i))))
          (letters (wanted-end-look-number w) (wanted-end-look w))))
    (define end-letters (letters (wanted-end-look-number w) (wanted-end-look w)))
    (define label-bytes
      (cond [(not label) #""]
            [else
             (define u (and (wanted-source w) (hash-ref units (wanted-source w) #f)))
             (define old? (and (wanted-number w) (not (hash-ref (rtf-overrides r) (int (car (wanted-number w))) #f)) (hash-ref pn-of (wanted-number w) #f)))
             (define l (letters->bytes label))
             (cond [(and u (unit-label u) (equal? label (hash-ref old-labels (unit-n u) #f))) (raw (car (unit-label u)) (cdr (unit-label u)))]
                   [(rtf-apple? r) (bytes-append #"{\\listtext\\tab " l #"\\tab }")]
                   [else (bytes-append (if old? #"{\\pntext\\pard\\plain" #"{\\listtext\\pard\\plain") end-letters #" " l #"\\tab }")])]))
    (define ending (case end [(paragraph) #"\\par"] [(cell) #"\\cell"] [(nested-cell) #"\\nestcell"] [(section) #"\\sect"] [else #""]))
    (bytes-append (ended (bytes-append (paragraph-start w level) #"\\plain\\uc1" usual)) label-bytes (items->bytes items s usual)
                  (cond [(eq? end 'text) #""] [(equal? end-letters usual) (ended ending)] [else (bytes-append #"{\\plain" end-letters ending #"}")])))

  ;; usual: the words of the look that is in effect, or #f where that is not known
  (define (items->bytes items s usual)
    (define (looking look b) (if (equal? look usual) b (bytes-append #"{" (ended (bytes-append #"\\plain" look)) b #"}")))
    (apply bytes-append
           (for/list ([i (in-list items)])
             (case (car i)
               [(text) (looking (letters (third i) (fourth i)) (letters->bytes (second i)))]
               [(thing)
                (define-values (n e look-number look more) (apply values (cdr i)))
                (define b (ended (thing-bytes n e more s)))
                (if look (looking (letters look-number look) b) b)]
               [else
                (define-values (n kind to inside) (apply values (cdr i)))
                (define thing (and n (hash-ref things n #f)))
                (define f (and thing (eq? (thing-kind thing) 'field-begin) (thing-data thing)))
                (define same? (and f (field-after f) (field-to f) (equal? to (if (eq? kind 'link) (link-of (field-instruction f)) (field-instruction f)))))
                (cond
                  [(and thing (eq? (thing-kind thing) 'page-number))
                   (define first-one (findf (lambda (i) (eq? (car i) 'text)) inside))
                   (if first-one (looking (letters (third first-one) (fourth first-one)) (ended (raw-spans thing))) (ended (raw-spans thing)))]
                  [same? (bytes-append (raw (field-from f) (field-inside f)) (items->bytes inside s #f) (raw (field-after f) (field-to f)))]
                  [else
                   (define said
                     (cond [(eq? kind 'field) to]
                           [(string-prefix? to "#") (format "HYPERLINK \\l \"~a\"" (string-replace (substring to 1) "\"" ""))]
                           [else (format "HYPERLINK \"~a\"" (string-replace to "\"" "%22"))]))
                   (bytes-append #"{\\field{\\*\\fldinst " (letters->bytes said) #"}{\\fldrslt" (let ([b (items->bytes inside s #f)]) (if (equal? b #"") #" " b)) #"}}")])]))))

  ;; ---- what is no letter

  (define (thing-bytes n e more s)
    (define thing (and n (hash-ref things n #f)))
    (define old (and n (hash-ref old-elements n #f)))
    (define (bookmark-name id) (for/or ([b (in-list (all-named (side-root is) 'w:bookmarkStart))]) (and (equal? (x-attr b 'w:id) id) (x-attr b 'w:name))))
    (case (x-name e)
      [(w:footnoteReference w:endnoteReference)
       (define now (or (note-in s e) (cannot "a note has no words")))
       (define before (and thing (note-in was old)))
       (cond
         [(and thing (equal? now before)) (raw-spans thing)]
         [thing
          (define st (cdr (thing-data thing)))
          (define span (last (thing-spans thing)))
          (bytes-append (apply bytes-append (for/list ([m (in-list (drop-right (thing-spans thing) 1))]) (raw (car m) (cdr m)))) (raw (car span) (story-from st)) (story-bytes st (x-kids now) is) (raw (story-end st) (cdr span)))]
         [else (bytes-append #"\\chftn{\\footnote" (if (named? e 'w:endnoteReference) #"\\ftnalt" #"") (story-bytes #f (x-kids now) is) #"}")])]
      [(w:commentReference)
       (cond [(and thing (equal? more (comment-in was (x-attr old 'w:id "")))) (raw-spans thing)]
             [(not more) (cannot "a comment has no words")]
             [else (comment-bytes (x-attr e 'w:id "") more)])]
      [(w:commentRangeStart w:commentRangeEnd)
       (cond [thing (raw-spans thing)]
             [(not more) #""]
             [else (bytes-append (if (named? e 'w:commentRangeStart) #"{\\*\\atrfstart " #"{\\*\\atrfend ") (letters->bytes (comment-name (x-attr e 'w:id ""))) #"}")])]
      [(w:footnoteRef w:endnoteRef) (if thing (raw-spans thing) #"\\chftn")]
      [(w:bookmarkStart) (if thing (raw-spans thing) (bytes-append #"{\\*\\bkmkstart " (letters->bytes (x-attr e 'w:name "")) #"}"))]
      [(w:bookmarkEnd) (if thing (raw-spans thing) (bytes-append #"{\\*\\bkmkend " (letters->bytes (or (bookmark-name (x-attr e 'w:id)) "")) #"}"))]
      [(w:drawing w:object w:pict)
       (define-values (before now) (values (and old (picture-in old)) (picture-in e)))
       (cond
         [(and thing (or (equal? e old) (not now))) (raw-spans thing)]
         [(and thing before (equal? (fourth before) (fourth now)) (second now) (third now) (equal? (part-at was (first before)) (part-at s (first now))))
          (define-values (wide high) (values (round (* 15 (second now))) (round (* 15 (third now)))))
          (with-words (raw-spans thing) (hasheq 'picwgoal wide 'pichgoal high 'picscalex 100 'picscaley 100))]
         [else (new-picture s now)])]
      [else (if thing (raw-spans thing) (cannot "it has a part of a kind that is only in .docx files"))]))
  (define (new-picture s now)
    (define bytes (and now (part-at s (first now))))
    (define-values (kind data)
      (cond [(not bytes) (values #f #f)] [(regexp-match? #rx#"^\211PNG" bytes) (values 'pngblip bytes)] [(regexp-match? #rx#"^\377\330" bytes) (values 'jpegblip bytes)]
            [(and (regexp-match? #rx#"^BM" bytes) (> (bytes-length bytes) 54)) (values 'dibitmap (subbytes bytes 14))] [else (values #f #f)]))
    (unless (and kind (second now) (third now)) (cannot "only pictures in the formats PNG, JPEG and BMP can be in it"))
    (define-values (wide high) (values (round (* 15 (second now))) (round (* 15 (third now)))))
    (define about (or (fourth now) ""))
    (define picture
      (bytes-append #"{\\pict" (if (string=? about "") #"" (bytes-append #"{\\*\\picprop{\\sp{\\sn wzDescription}{\\sv " (letters->bytes about) #"}}}")) (if (eq? kind 'dibitmap) (word kind 0) (word kind))
                    (word 'picw (round (second now))) (word 'pich (round (third now))) (word 'picwgoal wide) (word 'pichgoal high) #" " (string->bytes/latin-1 (bytes->hex-string data)) #"}"))
    (if (eq? kind 'dibitmap) picture (bytes-append #"{\\*\\shppict" picture #"}")))

  (define comment-names (make-hash))   ; w:id -> its name in the file
  (define next-comment
    (add1 (for/fold ([m 0]) ([th (in-hash-values things)]) (max m (case (thing-kind th) [(comment) (or (int (first (thing-data th))) 0)] [(comment-start comment-end) (or (int (thing-data th)) 0)] [else 0])))))
  (define (comment-name id)
    (hash-ref! comment-names id
               (lambda ()
                 (define n (let ([c (comment-in was id)]) (and c (equal? (x-attr (car c) 'rtf:n) (let ([now (comment-in is id)]) (and now (x-attr (car now) 'rtf:n)))) (int (x-attr (car c) 'rtf:n)))))
                 (or (and n (first (thing-data (hash-ref things n))))
                     (begin0 (digits next-comment) (set! next-comment (add1 next-comment)))))))
  (define (comment-bytes id c)
    (define-values (e more) (values (car c) (cdr c)))
    (when (and more (x-attr more 'w15:paraIdParent)) (cannot "an answer to a comment can only be kept in a .docx file"))
    (when (and more (member (x-attr more 'w15:done) '("1" "true"))) (cannot "that a comment is resolved can only be kept in a .docx file"))
    (define author (x-attr e 'w:author ""))
    (define initials (list->string (for/list ([w (in-list (string-split author))]) (string-ref w 0))))
    (bytes-append #"{\\*\\atnid " (letters->bytes initials) #"}{\\*\\atnauthor " (letters->bytes author) #"}\\chatn{\\*\\annotation{\\*\\atnref " (letters->bytes (comment-name id)) #"}{\\*\\atndate "
                  (letters->bytes (digits (date->stamp (minute (x-attr e 'w:date ""))))) #"}\\pard\\plain\\uc1 "
                  (apply bytes-append (add-between (for/list ([p (in-list (x-kids-named e 'w:p))]) (letters->bytes (string-append* (map x-text (all-named p 'w:t))))) #"\\par ")) #"}"))

  ;; ---- blocks

  ;; A paragraph as a piece. level: how deep in tables it is. end: what is to end it. stays?: whether its unit may stay where the row that it is in is defined anew.
  (define (paragraph p s level end label-of #:stays? [stays? #t])
    (define w (wanted-in s p))
    (define label (label-of p))
    (define n (wanted-source w))
    (define u (and (wanted-own? w) (not (hash-ref used n #f)) (hash-ref units n #f)))
    (define same?
      (and u (= (unit-level u) level) (equal? w (before n))
           (or (eq? end (unit-end u)) (and (memq end '(paragraph text)) (memq (unit-end u) '(paragraph text))))
           (or stays? (not (unit-defined? u)))
           (or (not (unit-settles? u)) (eqv? (unit-section u) section-now))
           (or (not (wanted-number w)) (same-list? (car (wanted-number w))))))
    (when u (hash-set! used n #t))
    (cond [same? (kept u (and (unit-label u) label (not (equal? label (hash-ref old-labels n #f))) label) (if (and (eq? end 'paragraph) (eq? (unit-end u) 'text)) #"\\par " #""))]
          [else (paragraph-bytes w s level end label)]))
  (define (stay! n)                    ; a unit that is no paragraph of its own in the document
    (define u (hash-ref units n))
    (when (or (hash-ref used n #f) (and (unit-settles? u) (not (eqv? (unit-section u) section-now)))) (cannot "a field that goes on over several paragraphs cannot be there twice, and its pages cannot be changed"))
    (hash-set! used n #t)
    (kept u #f #""))

  ;; -> pieces. end: what ends the last paragraph
  (define (blocks kids s level end label-of)
    (define all (filter (lambda (k) (and (x? k) (not (named? k 'w:tcPr 'w:sectPr)))) kids))
    (define last-one (and (pair? all) (last all)))
    ;; the paragraph that as-word.rkt puts behind a table at the end, while nothing is in it
    (define (only-there? k prev) (and (= level 0) (eq? k last-one) prev (named? prev 'w:tbl 'w:sdt) (not (x-attr k 'rtf:n)) (null? (wanted-items (wanted-in s k)))))
    (append*
     (for/list ([k (in-list all)] [prev (in-list (cons #f all))])
       (case (x-name k)
         [(w:p) (if (only-there? k prev) '() (list (paragraph k s level (if (eq? k last-one) end 'paragraph) label-of)))]
         [(w:tbl)
          ;; their rows would be those of one table
          (when (and prev (named? prev 'w:tbl)) (cannot "two tables need a line between them"))
          (table k s (add1 level) label-of)]
         [(w:proofErr) (if (and (x-attr k 'rtf:row) (int (x-attr k 'rtf:n))) (list (stay! (int (x-attr k 'rtf:n)))) '())]
         [(w:sdt)
          (define glued (x-attr k 'rtf:glued))
          (unless glued (cannot "a table of contents can only be put in a .docx file"))
          (unless (equal? k (hash-ref old-glued glued #f)) (cannot "a table of contents, or another field that goes on over several paragraphs, cannot be changed there"))
          (for-each label-of (all-named k 'w:p))
          (define-values (from to) (apply values (map int (string-split glued))))
          (let loop ([u (hash-ref units from)]) (cons (stay! (unit-n u)) (if (= (unit-n u) to) '() (loop (hash-ref next-unit u)))))]
         [(w:bookmarkStart w:bookmarkEnd w:commentRangeStart w:commentRangeEnd) '()]
         [else (cannot "it has a part of a kind that is only in .docx files")]))))

  ;; ---- tables

  ;; Where the cells of a row are, in twips from the left edge of the table, and what is said of them:
  ;; (list left header? cells). cells: (list left right merge fill borders) each
  (define (shape-of tbl w)
    (define widths (map (lambda (g) (or (int (x-attr g 'w:w)) 0)) (x-kids-named (or (kid tbl 'w:tblGrid) (x 'w:tblGrid '() '())) 'w:gridCol)))
    (define properties (kid w 'w:trPr))
    (when (or (kid properties 'w:ins) (kid properties 'w:del)) (cannot "rows and columns cannot be tracked as changes there. Turn off Track Changes, and then add or remove them"))
    (define edges (list->vector (reverse (for/fold ([all '(0)]) ([g (in-list widths)]) (cons (+ g (car all)) all)))))
    (define (edge i) (if (< i (vector-length edges)) (vector-ref edges i) (+ (vector-ref edges (sub1 (vector-length edges))) (* 1440 (- i (sub1 (vector-length edges)))))))
    (define start (or (int (val properties 'w:gridBefore)) 0))
    (define-values (made _next)
      (for/fold ([made '()] [at start]) ([c (in-list (x-kids-named w 'w:tc))])
        (define p (kid c 'w:tcPr))
        (when (or (kid p 'w:cellIns) (kid p 'w:cellDel)) (cannot "rows and columns cannot be tracked as changes there. Turn off Track Changes, and then add or remove them"))
        (define end (+ at (max 1 (or (int (val p 'w:gridSpan)) 1))))
        (define merge (kid p 'w:vMerge))
        (define fill (let ([f (kid p 'w:shd)]) (and f (x-attr f 'w:fill))))
        (values (cons (list (edge at) (edge end) (and merge (if (equal? (x-attr merge 'w:val) "restart") 'restart 'goes-on)) (and fill (regexp-match? #px"^[0-9A-Fa-f]{6}$" fill) (string-upcase fill)) (kid p 'w:tcBorders)) made) end)))
    (list (edge start) (and (kid properties 'w:tblHeader) #t) (reverse made)))
  (define rows-used (make-hasheqv))
  (define row-before #f)               ; the last row that was written, where it is as it was

  (define (table tbl s level label-of)
    (define all (x-kids-named tbl 'w:tr))
    (define numbers (map (lambda (w) (let ([n (int (x-attr w 'rtf:n))]) (and n (hash-ref old-rows n #f) n))) all))
    ;; the row of the file that this one is, or is most like
    (define (like i) (or (list-ref numbers i) (for/or ([j (in-range (sub1 i) -1 -1)]) (list-ref numbers j)) (for/or ([j (in-range (add1 i) (length all))]) (list-ref numbers j))))
    (append*
     (for/list ([w (in-list all)] [i (in-naturals)])
       (define n (list-ref numbers i))
       (define old (and n (not (hash-ref rows-used n #f)) (hash-ref old-rows n)))
       (define its (and old (hash-ref rows n)))
       (define its-cells (x-kids-named w 'w:tc))
       (define shape (shape-of tbl w))
       (define (cell-numbers w) (map (lambda (c) (x-attr c 'rtf:n)) (x-kids-named w 'w:tc)))
       (define same? (and old (equal? shape (shape-of (car old) (cdr old))) (equal? (cell-numbers w) (cell-numbers (cdr old))) (= (unit-level (table-row-end its)) level)))
       (when old (hash-set! rows-used n #t))
       (define-values (cell-end row-end) (if (= level 1) (values 'cell 'row) (values 'nested-cell 'nested-row)))
       (define inside
         (append* (for/list ([c (in-list its-cells)])
                    (define kids (filter (lambda (k) (and (x? k) (not (named? k 'w:tcPr)))) (x-kids c)))
                    (define last-one (and (pair? kids) (last kids)))
                    (append (blocks* kids s level cell-end label-of same?)
                            (if (and last-one (named? last-one 'w:p)) '() (list (bytes-append #"\\pard\\plain\\intbl" (if (> level 1) (word 'itap level) #"") (if (= level 1) #"\\cell " #"\\nestcell "))))))))
       (define (defined-in? all) (for/or ([u (in-list all)]) (unit-defined? u)))
       (cond
         [same?
          (define end (table-row-end its))
          (define stayed (for/hasheq ([p (in-list inside)] #:when (kept? p)) (values (kept-unit p) #t)))
          (define definitions (filter unit-defined? (remq end (table-row-units its))))
          ;; the row is defined by words that are gone, or by those of a row before it that is not there
          (define needs? (and (= level 1) (or (for/or ([u (in-list definitions)]) (not (hash-ref stayed u #f)))
                                              (and (null? definitions) (not (unit-defined? end)) (not (and row-before (eq? (hash-ref next-unit (table-row-end row-before) #f) (first (table-row-units its)))))))))
          (define end-piece (stay! (unit-n end)))
          (set! row-before its)
          (append (if needs? (list (bytes-append #"\\trowd" (ended (entries->bytes bs (table-row-entries its))))) '()) inside (list end-piece))]
         [else
          (define source (let ([k (like i)]) (and k (hash-ref old-rows k))))
          (define definition (definition-of tbl w shape source))
          (when old (hash-set! used (unit-n (table-row-end its)) #t))
          (set! row-before #f)
          (if (= level 1)
              (append (list (ended (bytes-append #"\\trowd" definition))) inside (list (bytes-append #"\\pard\\plain\\intbl" (ended (bytes-append #"\\trowd" definition)) #"\\row ")))
              (append inside (list (bytes-append #"\\pard\\plain\\intbl" (word 'itap level) #"{\\*\\nesttableprops\\trowd" definition #"\\nestrow}{\\nonesttables\\par }"))))]))))
  (define (blocks* kids s level end label-of stays?)
    (define last-one (and (pair? kids) (last kids)))
    (append* (for/list ([k (in-list kids)])
               (if (named? k 'w:p)
                   (list (paragraph k s level (if (eq? k last-one) end 'paragraph) label-of #:stays? stays?))
                   (blocks (list k) s level 'paragraph label-of)))))
  ;; The words that define a row, but for \trowd. source: (cons w:tbl w:tr) of a row of the file that it is like, or #f.
  (define (definition-of tbl w shape source)
    (define old-shape (and source (shape-of (car source) (cdr source))))
    (define old (and source (hash-ref rows (int (x-attr (cdr source) 'rtf:n)))))
    (define-values (row-entries _cells) (if old (row-definition (table-row-entries old)) (values '() '())))
    (define origin (if old (- (first (row-edges old)) (first old-shape)) 0))
    ;; how wide the row wants to be, with the space beside it, is true for as long as its edges are where they were
    (define (its-edges shape) (cons (first shape) (map second (third shape))))
    (define widths (if (and old (equal? (its-edges shape) (its-edges old-shape))) '() '(trwWidth trftsWidth trwWidthA trftsWidthA trwWidthB trftsWidthB)))
    (define lined? (and (not old) (kid (kid tbl 'w:tblPr) 'w:tblBorders) #t))
    (define (kept-words entries gone) (entries->bytes bs (reverse (filter (lambda (e) (not (memq (entry-name e) gone))) entries))))
    (define old-tcs (if source (x-kids-named (cdr source) 'w:tc) '()))
    (apply bytes-append
           (kept-words row-entries (append '(trowd trleft trhdr irow irowband lastrow cellx) widths))
           (if old #"" (word 'trgaph 108)) (word 'trleft (+ origin (first shape))) (if (second shape) (word 'trhdr) #"")
           (for/list ([c (in-list (x-kids-named w 'w:tc))] [its (in-list (third shape))] [i (in-naturals)])
             (define-values (left right merge fill borders) (apply values its))
             (define like (or (hash-ref old-cells (int (x-attr c 'rtf:n)) #f) (and (pair? old-tcs) (list-ref old-tcs (min i (sub1 (length old-tcs)))))))
             (define d (and like (table-cell-definition (hash-ref cells (int (x-attr like 'rtf:n))))))
             (define entries (if d (cell-definition-entries d) '()))
             (define old-fill (let ([n (number-of (reverse entries) 'clcbpat)]) (color-at r n)))
             (define same-borders? (and like (equal? borders (kid (kid like 'w:tcPr) 'w:tcBorders))))
             (define others
               (filter (lambda (e) (or same-borders? (not (or (border-of (entry-name e)) (border-word? (entry-name e))))))
                       entries))
             (bytes-append (case merge [(restart) (word 'clvmgf)] [(goes-on) (word 'clvmrg)] [else #""])
                           (kept-words others (append '(clvmgf clvmrg clmgf clmrg clwWidth clftsWidth) (if (equal? fill old-fill) '() '(clcbpat clcfpat clshdng clcbpatraw clcfpatraw clshdngraw))))
                           (cond [same-borders? #""]
                                 [borders (apply bytes-append (for*/list ([b (in-list '((w:top . clbrdrt) (w:left . clbrdrl) (w:bottom . clbrdrb) (w:right . clbrdrr)))] [e (in-value (kid borders (car b)))]
                                                                          #:when (and e (not (member (x-attr e 'w:val) '("nil" "none")))))
                                                                (define c (x-attr e 'w:color "auto"))
                                                                (bytes-append (word (cdr b)) (border-words (x-attr e 'w:val) (or (int (x-attr e 'w:sz)) 4) (and (not (equal? c "auto")) (string-upcase c))))))]
                                 [lined? (apply bytes-append (for/list ([n (in-list '(clbrdrt clbrdrl clbrdrb clbrdrr))]) (bytes-append (word n) #"\\brdrs\\brdrw10")))]
                                 [else #""])
                           (if (and fill (not (equal? fill old-fill))) (word 'clcbpat (color-number! t fill)) #"")
                           #"\\clftsWidth3" (word 'clwWidth (- right left)) (word 'cellx (+ origin right))))))

  ;; ---- a story

  ;; All that is in it, from behind the words that begin it to before the brace that ends it. st: the file's own one, or #f.
  (define (story-bytes st kids s)
    (define last-unit (and st (pair? (story-units st)) (last (story-units st))))
    (assembled (blocks kids s 0 (if (and last-unit (eq? (unit-end last-unit) 'text)) 'text 'paragraph) (labels-in s)) st))

  ;; The pieces as one. A unit that comes behind the one that it came behind is as it was. Any other gets the state back that it began in, with as many braces open as there were.
  (define (assembled pieces st)
    (define out (open-output-bytes))
    (define (close! depth) (for ([_i (in-range depth)]) (write-bytes #"}" out)))
    (define-values (last-one depth)
      (for/fold ([last-one 'start] [depth 0]) ([p (in-list pieces)])
        (cond
          [(bytes? p) (close! depth) (write-bytes p out) (values #f 0)]
          [else
           (define u (kept-unit p))
           (define goes-on? (if (eq? last-one 'start) (and st (pair? (story-units st)) (eq? u (car (story-units st)))) (and last-one (eq? (hash-ref next-unit last-one #f) u))))
           (unless goes-on?
             (close! depth)
             (define states (unit-entry-states u))
             (cond [(and (unit-fresh? u) (null? (cdr states))) (write-bytes (ended (word 'uc (state-fallback (car states)))) out)]
                   [else (write-bytes (apply bytes-append (add-between (for/list ([s (in-list states)]) (state->bytes bs s)) #"{")) out)]))
           (write-unit! p out)
           (values u (unit-open-after u))])))
    ;; what stands behind the last paragraph, such as Word's settings for itself
    (when st
      (define tail (raw (story-to st) (story-end st)))
      (define last-unit (and (pair? (story-units st)) (last (story-units st))))
      (cond [(and (pair? pieces) (if last-unit (eq? last-one last-unit) #f)) (write-bytes tail out)]
            [else (close! depth)
                  (unless (blank-bytes? tail) (write-bytes (make-bytes (sub1 (length (story-end-states st))) 123) out) (write-bytes tail out))]))
    (unless st (close! depth))
    (get-output-bytes out))
  (define (write-unit! p out)
    (define u (kept-unit p))
    (define label (kept-label p))
    (cond
      [label
       (define at (unit-label u))
       (define its (raw (car at) (cdr at)))
       (define old (let ([l (hash-ref old-labels (unit-n u) #f)]) (and l (letters->bytes l))))
       ;; the number stands in it as it is, or else all of it is written anew
       (define there (and old (positive? (bytes-length old)) (let ([all (regexp-match-positions* (byte-pregexp (bytes-append #"(?<![0-9A-Za-z'\\\\])" (regexp-quote old) #"(?![0-9A-Za-z])")) its)]) (and (pair? all) (last all)))))
       (write-bytes bs out (unit-from u) (car at))
       (cond [there (write-bytes its out 0 (car there)) (write-bytes (letters->bytes label) out) (write-bytes its out (cdr there))]
             [(rtf-apple? r) (write-bytes (bytes-append #"{\\listtext\\tab " (letters->bytes label) #"\\tab }") out)]
             [else (write-bytes (bytes-append #"{\\listtext\\pard\\plain " (letters->bytes label) #"\\tab }") out)])
       (write-bytes bs out (cdr at) (unit-to u))]
      [else (write-bytes bs out (unit-from u) (unit-to u))])
    (write-bytes (kept-more p) out))

  ;; ---- sections, pages, headers and footers

  (define sections (sections-of is))
  (define single? (and (= (length sections) 1) (= (vector-length old-sections) 1)))
  (define (section-number e) (let ([n (int (x-attr e 'rtf:n))]) (and n (< n (vector-length old-sections)) n)))
  (define same-order? (equal? (map section-number sections) (range (vector-length old-sections))))
  (define (page-of e)
    (define-values (size margins numbers columns) (values (kid e 'w:pgSz) (kid e 'w:pgMar) (kid e 'w:pgNumType) (kid e 'w:cols)))
    (define (n k name) (or (and k (int (x-attr k name))) 0))
    (hasheq 'type (or (val e 'w:type) "nextPage") 'width (n size 'w:w) 'height (n size 'w:h) 'wide? (and size (equal? (x-attr size 'w:orient) "landscape")) 'top (abs (n margins 'w:top)) 'bottom (abs (n margins 'w:bottom))
            'left (n margins 'w:left) 'right (n margins 'w:right) 'header (n margins 'w:header) 'footer (n margins 'w:footer) 'start (and numbers (int (x-attr numbers 'w:start)))
            'columns (list (or (and columns (int (x-attr columns 'w:num))) 1) (or (and columns (int (x-attr columns 'w:space))) 720)) 'title? (and (kid e 'w:titlePg) #t)))
  (define section-names
    (hasheq 'type '(sbknone sbkcol sbkpage sbkeven sbkodd) 'width '(pgwsxn) 'height '(pghsxn) 'wide? '(lndscpsxn) 'top '(margtsxn) 'bottom '(margbsxn) 'left '(marglsxn) 'right '(margrsxn) 'header '(headery) 'footer '(footery)
            'start '(pgnrestart pgncont pgnstarts) 'columns '(cols colsx colno colsr colw) 'title? '(titlepg)))
  (define (section-word k v)
    (case k
      [(type) (word (case v [("continuous") 'sbknone] [("nextColumn") 'sbkcol] [("evenPage") 'sbkeven] [("oddPage") 'sbkodd] [else 'sbkpage]))]
      [(wide?) (if v (word 'lndscpsxn) #"")] [(title?) (if v (word 'titlepg) #"")] [(start) (if v (bytes-append (word 'pgnstarts v) (word 'pgnrestart)) #"")]
      [(columns) (if (= (first v) 1) #"" (bytes-append (word 'cols (first v)) (word 'colsx (second v))))]
      [else (word (first (hash-ref section-names k)) v)]))
  (define whole-file (hasheq 'width 'paperw 'height 'paperh 'top 'margt 'bottom 'margb 'left 'margl 'right 'margr 'wide? 'landscape))
  ;; what of a section's page is another now, as (cons key value). In a file of one section the page may be said for all of the file, and is then changed there.
  (define changes-of
    (for/list ([e (in-list sections)])
      (define n (section-number e))
      (define-values (now before) (values (page-of e) (if n (page-of (vector-ref old-sections n)) (hasheq))))
      (define entries (if n (section-entries (list-ref (rtf-sections r) n)) '()))
      (for/list ([k (in-list (differing now before))]
                 #:unless (let ([name (hash-ref whole-file k #f)])
                            (and single? name (not (entry-named entries (first (hash-ref section-names k)))) (begin (set-word! t name (hash-ref now k)) #t))))
        (cons k (hash-ref now k)))))
  (define (same-story? now before)     ; two w:headerReference
    (define-values (a b) (values (root-at is (x-attr now 'r:id "")) (root-at was (x-attr before 'r:id ""))))
    (and (equal? a b) (equal? (side-links (story-side is (part-of is now))) (side-links (story-side was (part-of was before))))))
  (define (story-of e name)            ; the reference in the file's own section that is the same one
    (define n (section-number e))
    (and n (for/first ([f (in-list (references (vector-ref old-sections n)))] #:when (and (eq? (x-name f) (x-name name)) (equal? (x-attr f 'w:type) (x-attr name 'w:type)))) f)))
  (define facing? (and (kid (side-settings is) 'w:evenAndOddHeaders) #t))
  (define (stays-as-it-is? e changes)
    (define n (section-number e))
    (and same-order? n (null? changes)
         (= (length (references e)) (length (references (vector-ref old-sections n))))
         (for/and ([f (in-list (references e))]) (let ([o (story-of e f)]) (and o (same-story? f o))))))
  (define (section-bytes e changes first?)
    (define n (or (section-number e) 0))
    (define its (list-ref (rtf-sections r) n))
    (define gone (append-map (lambda (c) (hash-ref section-names (car c))) changes))
    (define entries (filter (lambda (en) (not (memq (entry-name en) gone))) (section-entries its)))
    (define headers
      (for/list ([f (in-list (references e))])
        (define old (story-of e f))
        (define st (and old (assq (string->symbol (x-attr old 'rtf:story "")) (section-stories its))))
        (cond [(and st (same-story? f old)) (raw (car (second st)) (cdr (second st)))]
              [else
               (define kids (x-kids (root-at is (x-attr f 'r:id ""))))
               (define s (story-side is (part-of is f)))
               (define name
                 (string-append (if (named? f 'w:headerReference) "header" "footer") (case (x-attr f 'w:type) [("first") "f"] [("even") "l"] [else (if facing? "r" "")])))
               (if st
                   (bytes-append (raw (car (second st)) (story-from (third st))) (story-bytes (third st) kids s) (raw (story-end (third st)) (cdr (second st))))
                   (bytes-append #"{" (ended (word (string->symbol name))) (story-bytes #f kids s) #"}"))])))
    (define words (bytes-append (entries->bytes bs entries) (apply bytes-append (map (lambda (c) (section-word (car c) (cdr c))) (sort changes symbol<? #:key car)))))
    (if (and first? (equal? words #"") (null? headers) (null? (section-entries its))) #"" (bytes-append (ended (bytes-append #"\\sectd" words)) (apply bytes-append headers))))

  ;; ---- all of it

  (define label-of (labels-in is))
  (define last-unit (let ([all (story-units (rtf-story r))]) (and (pair? all) (last all))))
  (define settling (for/fold ([h (hasheqv)]) ([u (in-list (story-units (rtf-story r)))] #:when (unit-settles? u)) (hash-update h (unit-section u) (lambda (l) (cons u l)) '())))
  (define first-section (car sections))
  (define pieces
    (let loop ([kids (filter (lambda (k) (and (x? k) (not (named? k 'w:sectPr)))) (body-of is))] [sections sections] [changes changes-of] [as-before? #t])
      (define-values (its others) (splitf-at kids (lambda (k) (not (and (named? k 'w:p) (kid (kid k 'w:pPr) 'w:sectPr))))))
      (define e (car sections))
      (define stays? (and as-before? (stays-as-it-is? e (car changes))))      ; a section can have words of the one before it
      (set! section-now (and stays? (section-number e)))
      (define ending (and (pair? others) (car others)))
      (define made
        (append (blocks its is 0 (if (and (not ending) last-unit (memq (unit-end last-unit) '(text section))) (unit-end last-unit) 'paragraph) label-of)
                (if ending (list (paragraph ending is 0 'section label-of)) '())))
      (define stayed (for/hasheq ([p (in-list made)] #:when (kept? p)) (values (kept-unit p) #t)))
      (define said? (and stays? (for/and ([u (in-list (hash-ref settling (section-number e) '()))]) (hash-ref stayed u #f))))
      (define start (if said? #"" (section-bytes e (car changes) (eq? e first-section))))
      (append (if (equal? start #"") '() (list start)) made
              (if ending (loop (cdr others) (cdr sections) (cdr changes) stays?) '()))))
  (define text (assembled pieces (rtf-story r)))
  (define (toggled? name) (not (eq? (and (kid (side-settings was) name) #t) (and (kid (side-settings is) name) #t))))
  (when (toggled? 'w:trackRevisions) (set-word! t 'revisions (and (kid (side-settings is) 'w:trackRevisions) #t)))
  (when (toggled? 'w:evenAndOddHeaders) (set-word! t 'facingp facing?))
  (when (toggled? 'w:documentProtection) (set-word! t 'enforceprot (if (kid (side-settings is) 'w:documentProtection) 1 0)))
  (bytes-append (prelude t) text (raw (story-end (rtf-story r)) (bytes-length bs))))

;; ---- the check --------------------------------------------------------------------------------------

;; Read again, the file must give what was wanted: a mistake here must not reach a person's file.
(define (check-same word new-bytes)
  (define new (made-package (make new-bytes)))
  (define (read p) (as-read (with-used-columns p) #:time minute))
  (check-same-text cannot (read word) (read new))
  (define (pages-in p)
    (for/list ([page (in-list (docx-pages (open-docx p)))]) (map (lambda (part) (part page)) (list page-width page-height page-top page-bottom page-left page-right))))
  (define-values (a b) (values (pages-in word) (pages-in new)))
  (unless (and (= (length a) (length b)) (andmap (lambda (a b) (andmap (lambda (a b) (<= (abs (- a b)) 2)) a b)) a b))
    (log-warning "rackmac-rtf: a page would not come out as it is here: ~a ~a" a b)
    (cannot "the pages would not have the size and the margins that they have here"))
  (define-values (wanted got) (values (stories-in word) (stories-in new)))
  (for ([key (in-list (remove-duplicates (append (hash-keys wanted) (hash-keys got))))])
    (define (its p all) (read (story-package p (hash-ref all key #f))))
    (define-values (a b) (values (its word wanted) (its new got)))
    ;; where there is none shows what an empty one shows
    (unless (and (blank? a) (blank? b)) (check-same-text cannot a b))))
;; A row in RTF says itself how wide its cells are, and a table has no columns of its own. So one that no row uses any longer, as when the widest row was deleted, is not there.
(define (with-used-columns p)
  (define (with-value e name n)        ; w:tcPr or w:trPr
    (struct-copy x e [kids (filter values (map (lambda (k) (cond [(not (named? k name)) k] [(= n (if (eq? name 'w:gridSpan) 1 0)) #f] [else (x name (list (cons 'w:val (number->string n))) '())])) (x-kids e)))]))
  (define (table e)
    (define rows (x-kids-named e 'w:tr))
    (define (start w) (or (int (val (kid w 'w:trPr) 'w:gridBefore)) 0))
    (define (span c) (max 1 (or (int (val (kid c 'w:tcPr) 'w:gridSpan)) 1)))
    (define used
      (sort (hash-keys (for*/fold ([h (hasheqv)]) ([w (in-list rows)])
                         (for/fold ([h (hash-set h (start w) #t)] [at (start w)] #:result h) ([c (in-list (x-kids-named w 'w:tc))]) (values (hash-set h (+ at (span c)) #t) (+ at (span c))))))
            <))
    (define place (for/hasheqv ([edge (in-list used)] [i (in-naturals)]) (values edge i)))
    (define (row w)
      (define-values (kids _at)
        (for/fold ([kids '()] [at (start w)]) ([k (in-list (x-kids w))])
          (cond [(named? k 'w:trPr) (values (cons (with-value k 'w:gridBefore (hash-ref place (start w))) kids) at)]
                [(named? k 'w:tc)
                 (define end (+ at (span k)))
                 (define n (- (hash-ref place end) (hash-ref place at)))
                 (values (cons (struct-copy x k [kids (map (lambda (k) (if (named? k 'w:tcPr) (with-value k 'w:gridSpan n) (tight k))) (x-kids k))]) kids) end)]
                [else (values (cons k kids) at)])))
      (struct-copy x w [kids (reverse kids)]))
    (define (grid g)
      (define widths (list->vector (map (lambda (c) (or (int (x-attr c 'w:w)) 0)) (x-kids-named g 'w:gridCol))))
      (struct-copy x g [kids (for/list ([from (in-list used)] [to (in-list (cdr used))])
                               (x 'w:gridCol (list (cons 'w:w (number->string (for/sum ([i (in-range from (min to (vector-length widths)))]) (vector-ref widths i))))) '()))]))
    (if (null? rows) e (struct-copy x e [kids (map (lambda (k) (cond [(named? k 'w:tr) (row k)] [(named? k 'w:tblGrid) (grid k)] [else k])) (x-kids e))])))
  (define (tight e) (cond [(not (x? e)) e] [(named? e 'w:tbl) (table e)] [else (struct-copy x e [kids (map tight (x-kids e))])]))
  (define name "word/document.xml")
  (define all (package-xdoc p name))
  ;; without a table nothing changes, and a long document need not be read once more
  (if (null? (all-named (xdoc-root all) 'w:tbl)) p (package-set p name (struct-copy xdoc all [root (tight (xdoc-root all))]))))

;; (list section kind type) -> the name of its part
(define (stories-in p)
  (define root (xdoc-root (package-xdoc p "word/document.xml")))
  (define links (for/hash ([e (in-list (x-elements (xdoc-root (package-xdoc p "word/_rels/document.xml.rels"))))]) (values (x-attr e 'Id "") (x-attr e 'Target ""))))
  (for*/hash ([(e i) (in-indexed (all-named root 'w:sectPr))] [f (in-list (x-elements e))] #:when (named? f 'w:headerReference 'w:footerReference))
    (values (list i (x-name f) (x-attr f 'w:type "default")) (resolve-target "word/document.xml" (hash-ref links (x-attr f 'r:id "") "")))))
(define (in-indexed l) (in-parallel l (in-naturals)))
