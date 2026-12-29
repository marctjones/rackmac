#lang racket/base
;; A note as a new Word document (rackmac #613, #902), for somebody who has Word and not Rackmac. It has what the note shows: headings, lists and quotes are Word's own, with styles that
;; a person can change there, so its outline, a table of contents and the numbers of a list work.
;;
;; What only means something beside the note's other files is there as its words alone: a link to another note or to a file. A link to a heading of the note leads there. The fields at
;; the top of the note and hidden comments (<!-- -->) are not in it. Markdown has no marks of its own for <u>, <sub> and <sup>, so those do here what they say; other HTML is there as it
;; is written, as the note shows it.
(require racket/contract/base racket/list racket/string net/url-string net/url-structs
         (prefix-in md: "../rackmac-markdown/main.rkt") "../rackmac-markdown/footnotes.rkt" "html-marks.rkt" (only-in "../rackmac-markdown/headings.rkt" inlines->text slug)
         (only-in "../rackmac-docx/main.rkt" docx docx? docx-body docx-main docx-pkg open-docx plain-docx-bytes run-items struct:docx) (only-in "../rackmac-docx/leftovers.rkt" without-leftovers)
         (only-in "../rackmac-docx/ops.rkt" call-with-id-source) "../rackmac-docx/package.rkt" (only-in "../rackmac-docx/pictures.rkt" picture-run with-picture-part) "../rackmac-docx/xml.rkt")
(provide
 (contract-out
  [struct word-picture ([bytes bytes?] [width exact-positive-integer?] [height exact-positive-integer?])]       ; PNG, JPEG, GIF or BMP, and its size, 96 to the inch
  [web-address (-> string? (or/c #f string?))]         ; a link's target as Word takes it, or #f for one that is not of the web or of mail
  ;; paper: how wide and how high, in points. picture: what a picture's target names, or #f when it is not there. drawn: what stands for a block that is in no other, such as a
  ;; chart: a picture and what it shows, a sentence that says why there is none, or #f for the block itself. Also gives the targets of the pictures that are not there.
  ;; template: a document whose styles, page, headers and footers this one gets, as an organization has one. Its paper goes before paper, and its own text is not there.
  [template-refused (-> docx? any)]     ; fails, in words for the person, for a document that cannot be a template
  [note->docx (->* (md:document? #:picture (-> string? (or/c #f word-picture?)))
                   (#:title (or/c #f string?) #:paper (cons/c (>/c 0) (>/c 0)) #:template (or/c #f docx?) #:drawn (-> md:block? (or/c #f string? (cons/c word-picture? string?))))
                   (values bytes? (listof string?)))]))
(struct word-picture (bytes width height))

(define word-space "http://schemas.openxmlformats.org/wordprocessingml/2006/main")
(define relation-space "http://schemas.openxmlformats.org/officeDocument/2006/relationships")
(define content-space "application/vnd.openxmlformats-officedocument.wordprocessingml.")

;; An element. kids: elements, strings, lists of them, and #f for what is not there.
(define (e name #:at [attributes '()] . kids)
  (x name (for/list ([a (in-list attributes)]) (cons (car a) (if (number? (cdr a)) (number->string (cdr a)) (cdr a)))) (filter values (flatten kids))))
(define (val name v) (e name #:at (list (cons 'w:val v))))
(define (writable s) (list->string (for/list ([c (in-string s)] #:unless (or (char<? c #\space) (memv c '(#\uFFFE #\uFFFF #\rubout)))) c)))

;; ---- what is the same in each -----------------------------------------------------------------------

;; In twips, 1440 to an inch.
(define margin 1440)
(define step 360)              ; how much further in a list or a quote stands
(define least-wide 1440)       ; what is left for the words, however deep they are
(define last-level 8)          ; Word has nine
(define most-columns 63)       ; a table with more, and Word calls the file damaged
(define code-font '((w:ascii . "Consolas") (w:hAnsi . "Consolas") (w:cs . "Consolas")))
(define (style type id name #:usual? [usual? #f] #:on [on (and (equal? type "paragraph") (not usual?) "Normal")] #:next [next #f] . rest)
  (e 'w:style #:at (append (list (cons 'w:type type)) (if usual? '((w:default . "1")) '()) (list (cons 'w:styleId id)))
     (val 'w:name name) (and on (val 'w:basedOn on)) (and next (val 'w:next next)) (e 'w:qFormat) rest))
(define (heading-style level)
  (define half-points (list-ref '(32 26 24 22 22 22) (sub1 level)))
  (style "paragraph" (format "Heading~a" level) (format "heading ~a" level) #:next "Normal"
         (e 'w:pPr (e 'w:keepNext) (e 'w:keepLines) (e 'w:spacing #:at (list (cons 'w:before (if (= level 1) 320 240)) '(w:after . 80))) (val 'w:outlineLvl (sub1 level)))
         (e 'w:rPr (e 'w:b) (e 'w:bCs) (and (= level 6) (e 'w:i)) (val 'w:sz half-points) (val 'w:szCs half-points))))
(define sides '(w:top w:left w:bottom w:right w:insideH w:insideV))
(define (line side [color "BFBFBF"] [size 4] [space 0]) (e side #:at (list '(w:val . "single") (cons 'w:sz size) (cons 'w:space space) (cons 'w:color color))))
(define shade (e 'w:shd #:at '((w:val . "clear") (w:color . "auto") (w:fill . "F2F2F2"))))
(define styles
  (e 'w:styles #:at (list (cons 'xmlns:w word-space))
     (e 'w:docDefaults
        (e 'w:rPrDefault (e 'w:rPr (e 'w:rFonts #:at '((w:ascii . "Calibri") (w:hAnsi . "Calibri") (w:eastAsia . "Calibri") (w:cs . "Calibri"))) (val 'w:sz 22) (val 'w:szCs 22)))
        (e 'w:pPrDefault (e 'w:pPr (e 'w:spacing #:at '((w:after . 160) (w:line . 259) (w:lineRule . "auto"))))))
     (style "paragraph" "Normal" "Normal" #:usual? #t)
     (for/list ([level (in-range 1 7)]) (heading-style level))
     (style "paragraph" "ListParagraph" "List Paragraph" (e 'w:pPr (e 'w:contextualSpacing)))
     (style "paragraph" "Quote" "Quote" (e 'w:pPr (e 'w:pBdr (line 'w:left "BFBFBF" 18 8)) (e 'w:ind #:at (list (cons 'w:left step)))) (e 'w:rPr (val 'w:color "404040")))
     (style "paragraph" "Code" "Code" (e 'w:pPr shade (e 'w:spacing #:at '((w:line . 240) (w:lineRule . "auto")))) (e 'w:rPr (e 'w:rFonts #:at code-font) (val 'w:sz 19) (val 'w:szCs 19)))
     (style "paragraph" "TableText" "Table Text" (e 'w:pPr (e 'w:spacing #:at '((w:before . 40) (w:after . 40) (w:line . 240) (w:lineRule . "auto")))))
     (style "character" "CodeLetters" "Code Letters" (e 'w:rPr (e 'w:rFonts #:at code-font) shade))
     (style "character" "Hyperlink" "Hyperlink" (e 'w:rPr (val 'w:color "0563C1") (val 'w:u "single")))
     (style "paragraph" "FootnoteText" "footnote text" (e 'w:pPr (e 'w:spacing #:at '((w:after . 0) (w:line . 240) (w:lineRule . "auto")))) (e 'w:rPr (val 'w:sz 20) (val 'w:szCs 20)))
     (style "character" "FootnoteReference" "footnote reference" (e 'w:rPr (val 'w:vertAlign "superscript")))
     (e 'w:style #:at '((w:type . "table") (w:default . "1") (w:styleId . "TableNormal")) (val 'w:name "Normal Table")
        (e 'w:tblPr (e 'w:tblInd #:at '((w:w . 0) (w:type . "dxa")))
           (e 'w:tblCellMar (for/list ([side '(w:top w:left w:bottom w:right)] [wide '(0 108 0 108)]) (e side #:at (list (cons 'w:w wide) '(w:type . "dxa")))))))
     (style "table" "TableGrid" "Table Grid" #:on "TableNormal" (e 'w:tblPr (e 'w:tblBorders (map line sides))))))
;; Without it Word opens the document as one of an old version.
(define settings
  (e 'w:settings #:at (list (cons 'xmlns:w word-space))
     (e 'w:compat (e 'w:compatSetting #:at '((w:name . "compatibilityMode") (w:uri . "http://schemas.microsoft.com/office/word") (w:val . "15"))))))

;; The marks of a list. The box of a task stands in the place of its bullet, as it does in the note.
(define (box-of task) (case task [(done) "\u2611"] [(cancelled) "\u2612"] [(in-progress) "\u25EA"] [else "\u2610"]))
(define marks                  ; what is asked for -> the text of each level
  (append (list (cons 'bullet (lambda (level) (list-ref '("\u2022" "\u25E6" "\u25AA") (remainder level 3)))))
          (for/list ([task '(open in-progress done cancelled)]) (cons task (lambda (_level) (box-of task))))
          (list (cons "." (lambda (level) (format "%~a." (add1 level)))) (cons ")" (lambda (level) (format "%~a)" (add1 level)))))))
(define (mark-number kind) (index-where marks (lambda (m) (equal? (car m) kind))))
;; numbered: (list id mark level start), of each numbered list. The bullets have the numbers from 1 on, as in marks.
;; first-kind first-list: the numbers from which on these are free, where a template has lists of its own. -> how the lists look, and the lists.
(define (numbering numbered first-kind first-list)
  (values
     (for/list ([m (in-list marks)] [i (in-naturals first-kind)])
       (e 'w:abstractNum #:at (list (cons 'w:abstractNumId i))
          (val 'w:multiLevelType "hybridMultilevel")
          (for/list ([level (in-range (add1 last-level))])
            (e 'w:lvl #:at (list (cons 'w:ilvl level))
               (val 'w:start 1) (val 'w:numFmt (if (string? (car m)) "decimal" "bullet")) (val 'w:lvlText ((cdr m) level)) (val 'w:lvlJc "left")
               (e 'w:pPr (e 'w:ind #:at (list (cons 'w:left (* step (add1 level))) (cons 'w:hanging step))))
               (and (not (memv (car m) '(bullet "." ")"))) (e 'w:rPr (e 'w:rFonts #:at '((w:ascii . "Segoe UI Symbol") (w:hAnsi . "Segoe UI Symbol") (w:eastAsia . "Segoe UI Symbol"))))))))) 
     (append
      (for/list ([_ (in-list marks)] [i (in-naturals)]) (e 'w:num #:at (list (cons 'w:numId (+ first-list i))) (val 'w:abstractNumId (+ first-kind i))))
      (for/list ([n (in-list numbered)])
       (define-values (id mark level start) (apply values n))
       (e 'w:num #:at (list (cons 'w:numId id)) (val 'w:abstractNumId (+ first-kind (mark-number mark))) (e 'w:lvlOverride #:at (list (cons 'w:ilvl level)) (val 'w:startOverride start)))))))

;; ---- a template -------------------------------------------------------------------------------------

;; Its styles with those of ours that it has not got, and where each of ours is: our id -> its id. They are the same by their names, which are English in the file whatever Word speaks.
(define (styles-with-ours theirs)
  (define all (x-kids-named theirs 'w:style))
  (define (its-type s) (x-attr s 'w:type))
  (define (its-name s) (string-downcase (or (its-val s 'w:name) "")))
  (define taken (map (lambda (s) (x-attr s 'w:styleId)) all))
  (define ours (x-kids-named styles 'w:style))
  (define found
    (for/hash ([o (in-list ours)])
      (define its (findf (lambda (s) (and (equal? (its-type s) (its-type o)) (if (x-attr o 'w:default) (member (x-attr s 'w:default) '("1" "true" "on")) (string=? (its-name s) (its-name o))))) all))
      (define id (x-attr o 'w:styleId))
      (values id (if its (x-attr its 'w:styleId) (let free ([id id]) (if (member id taken) (free (string-append id "N")) id))))))
  (define new (filter (lambda (o) (not (member (hash-ref found (x-attr o 'w:styleId)) taken))) ours))
  (define (renamed o)
    (x 'w:style (map (lambda (a) (if (eq? (car a) 'w:styleId) (cons 'w:styleId (hash-ref found (cdr a))) a)) (x-attrs o))
       (map (lambda (k) (if (memq (x-name k) '(w:basedOn w:next)) (val (x-name k) (hash-ref found (x-attr k 'w:val))) k)) (x-kids o))))
  (values (struct-copy x theirs [kids (append (x-kids theirs) (map renamed new))]) found))
(define (its-val e name) (let ([k (x-kid e name)]) (and k (x-attr k 'w:val))))
(define (numbers-of root name attribute) (if root (filter values (map (lambda (k) (string->number (or (x-attr k attribute) ""))) (x-kids-named root name))) '()))
;; In a w:numbering all looks of lists come before the lists.
(define (numbering-with theirs looks lists)
  (define-values (before after) (splitf-at (if theirs (x-kids theirs) '()) (lambda (k) (not (and (x? k) (memq (x-name k) '(w:num w:numIdMacAtCleanup)))))))
  (define-values (last-things nums) (partition (lambda (k) (and (x? k) (eq? (x-name k) 'w:numIdMacAtCleanup))) after))
  (x 'w:numbering (if theirs (x-attrs theirs) (list (cons 'xmlns:w word-space))) (append before looks nums lists last-things)))
(define main-type (string-append content-space "document.main+xml"))
(define (template-refused d)
  (when (regexp-match? #rx"(?i:macroenabled)" (or (content-type (docx-pkg d) (docx-main d)) ""))
    (raise-user-error "The template has macros, which a .docx file cannot have. Save it in Word as a template without macros, .dotx.")))
;; A document made of a template is a document.
(define (as-document p main)
  (define types "[Content_Types].xml")
  (define xd (package-xdoc p types))
  (define (its k) (if (and (x? k) (x-attr k 'PartName) (string-ci=? (x-attr k 'PartName) (string-append "/" main))) (struct-copy x k [attrs (map (lambda (a) (if (eq? (car a) 'ContentType) (cons 'ContentType main-type) a)) (x-attrs k))]) k))
  (package-set p types (struct-copy xdoc xd [root (struct-copy x (xdoc-root xd) [kids (map its (x-kids (xdoc-root xd)))])])))

;; ---- addresses --------------------------------------------------------------------------------------

;; Word calls a file damaged when an address in it is not written as one.
(define (web-address target)
  (define written
    (string-append*
     (for/list ([c (in-string (regexp-replace* #px"%(?![0-9A-Fa-f]{2})" target "%25"))])
       (if (regexp-match? #px"[A-Za-z0-9._~:/?#@!$&'()*+,;=%-]" (string c))
           (string c)
           (string-append* (for/list ([b (in-bytes (string->bytes/utf-8 (string c)))]) (string-append "%" (if (< b 16) "0" "") (string-upcase (number->string b 16)))))))))
  (define its (with-handlers ([exn:fail? (lambda (_) #f)]) (string->url written)))
  (cond [(regexp-match? #px"^(?i:mailto:)[^@:/?#]+@[^@:/?#]+(?:[?][^#]*)?$" written) written]
        [(and its (regexp-match? #px"^(?i:https?://)[^#]*(?:#[^#]*)?$" written) (url-host its) (regexp-match? #px"^[A-Za-z0-9.-]+$" (url-host its))) written]
        [else #f]))

;; ---- the document -----------------------------------------------------------------------------------

;; Where a block stands. left: how far in, in twips. levels: how many lists it is in. quoted?: in a quote. loose?: with room between the items. mark: #f, or (cons number-id level), for the
;; first paragraph of an item.
(struct place (left levels quoted? loose? mark))
(define outermost (place 0 0 #f #t #f))
;; Letters: bold? italic? struck? code? link?
;; html: the names of the HTML marks around it, "u", "sub" and "sup".
(struct letters (bold? italic? struck? code? link? html))
(define plain (letters #f #f #f #f #f '()))
(define (letters->x l styled)
  (define its
    (filter values
            (list (cond [(letters-link? l) (val 'w:rStyle (styled "Hyperlink"))] [(letters-code? l) (val 'w:rStyle (styled "CodeLetters"))] [else #f])
                  (and (letters-link? l) (letters-code? l) (e 'w:rFonts #:at code-font))
                  (and (letters-bold? l) (e 'w:b)) (and (letters-italic? l) (e 'w:i)) (and (letters-struck? l) (e 'w:strike))
                  (and (member "u" (letters-html l)) (e 'w:u #:at '((w:val . "single"))))
                  (cond [(findf (lambda (n) (member n '("sub" "sup"))) (letters-html l)) => (lambda (n) (val 'w:vertAlign (if (string=? n "sub") "subscript" "superscript")))] [else #f]))))
  (and (pair? its) (e 'w:rPr its)))
(define line-break (e 'w:br))
(define (comment? html) (regexp-match? #px"^\\s*(?:<!--.*?-->\\s*)+$" html))

(define (note->docx doc #:picture picture #:title [title #f] #:paper [paper '(612 . 792)] #:template [template #f] #:drawn [drawn (lambda (_b) #f)])
  (when template (template-refused template))
  (define new (or template (open-docx (plain-docx-bytes ""))))
  (call-with-id-source new (lambda () (write-note doc picture title paper drawn new (and template #t)))))

;; new: the document to begin with.
(define (write-note doc picture title paper drawn new template?)
  (define source (md:document-text doc))
  (define (twips points) (inexact->exact (round (* 20 points))))
  (define section                 ; the paper, its margins, and what is above and below on each page
    (or (and template? (for/last ([b (in-list (docx-body new))] #:when (and (x? b) (eq? (x-name b) 'w:sectPr))) (struct-copy x b [kids (filter (lambda (k) (not (and (x? k) (eq? (x-name k) 'w:sectPrChange)))) (x-kids b))])))
        (let-values ([(wide high) (values (twips (car paper)) (twips (cdr paper)))])
          (e 'w:sectPr (e 'w:pgSz #:at (append (list (cons 'w:w wide) (cons 'w:h high)) (if (> wide high) '((w:orient . "landscape")) '())))
             (e 'w:pgMar #:at (append (for/list ([side '(w:top w:right w:bottom w:left)]) (cons side margin)) '((w:header . 720) (w:footer . 720) (w:gutter . 0))))))))
  (define (measure of side usual) (let ([k (x-kid section of)]) (or (and k (string->number (or (x-attr k side) ""))) usual)))
  (define most-wide (max least-wide (- (measure 'w:pgSz 'w:w 12240) (measure 'w:pgMar 'w:left margin) (measure 'w:pgMar 'w:right margin))))
  ;; a margin below zero is one that a header may not move
  (define most-high (max least-wide (- (measure 'w:pgSz 'w:h 15840) (abs (measure 'w:pgMar 'w:top margin)) (abs (measure 'w:pgMar 'w:bottom margin)) 720)))         ; with a line of words above or below it

  (define (part-named name)       ; of the template, or #f
    (define r (findf (lambda (r) (equal? (rel-type r) (string-append relation-space "/" name))) (part-rels (docx-pkg new) (docx-main new))))
    (and r (resolve-target (docx-main new) (rel-target r))))
  (define (part-root name) (let* ([its (part-named name)] [xd (and its (package-xdoc (docx-pkg new) its))]) (and xd (xdoc-root xd))))
  (define its-styles (and template? (part-root "styles")))
  (define its-numbering (and template? (part-root "numbering")))
  (define-values (all-styles style-ids) (if its-styles (styles-with-ours its-styles) (values styles (hash))))
  (define (styled id) (hash-ref style-ids id id))
  (define first-kind (add1 (apply max -1 (numbers-of its-numbering 'w:abstractNum 'w:abstractNumId))))
  (define first-list (add1 (apply max 0 (numbers-of its-numbering 'w:num 'w:numId))))

  ;; What the text leads to: the document so far, with its pictures, each once, and the addresses.
  (define so-far new)
  (define picture-ids (make-hash))
  (define (picture-id bytes)
    (hash-ref! picture-ids bytes (lambda () (define-values (with id) (with-picture-part so-far (docx-main so-far) bytes)) (set! so-far with) id)))
  (define addresses (make-hash))
  (define (address-id a) (hash-ref! addresses a (lambda () (format "rLink~a" (add1 (hash-count addresses))))))
  (define missing '())
  (define numbered '())
  (define (new-list! mark level start)
    (define id (+ first-list (length marks) (length numbered)))
    (set! numbered (cons (list id mark level start) numbered))
    id)

  ;; Words with their tabs and line breaks.
  (define (words->run s [l plain])
    (e 'w:r (letters->x l styled)
       (for/list ([piece (in-list (regexp-match* #rx"[\t\n]|[^\t\n]+" s))])
         (cond [(string=? piece "\t") (e 'w:tab)] [(string=? piece "\n") line-break] [else (e 'w:t #:at '((xml:space . "preserve")) (writable piece))]))))

  ;; ---- headings, which links lead to: the first with a name has it
  (define bookmarks (make-hash))         ; name -> (cons number heading)
  (define (note-headings! b)
    (cond [(md:heading? b) (hash-ref! bookmarks (slug (inlines->text (md:block-inlines b))) (lambda () (cons (add1 (hash-count bookmarks)) b)))]
          [(md:block-quote? b) (for-each note-headings! (md:block-quote-children b))]
          [(md:list-block? b) (for ([i (in-list (md:list-block-children b))]) (for-each note-headings! (md:list-item-children i)))]
          [else (void)]))
  (for-each note-headings! (md:document-children doc))
  (define (bookmark-name number) (format "_Heading~a" number))
  (define (heading-named name) (let ([its (hash-ref bookmarks (slug name) #f)]) (and its (bookmark-name (car its)))))

  ;; ---- footnotes, which are Word's own: at the first mark of each, and any other mark of it is its number
  (define notes (document-footnotes doc))
  (define cited '())                     ; those that are at the foot of a page, the last first. Word has their numbers from 1, in the order of the marks
  (define in-footnote? #f)
  (define (raised-number f) (e 'w:r (e 'w:rPr (val 'w:vertAlign "superscript")) (e 'w:t (number->string (footnote-number f)))))
  (define (mark->run i l)
    (define its (footnote-of notes i))
    (cond
      [(not its) (words->run (written i) l)]
      [(or in-footnote? (memq its cited)) (raised-number its)]
      [else (set! cited (cons its cited))
            (e 'w:r (e 'w:rPr (val 'w:rStyle (styled "FootnoteReference"))) (e 'w:footnoteReference #:at (list (cons 'w:id (+ first-note (length cited) -1)))))]))
  ;; What of a paragraph stands there: without the words of its footnotes, but for those that no mark leads to.
  (define (paragraphs is at)
    (define-values (before its-notes) (paragraph-parts is))
    (define others (filter (lambda (n) (let ([f (footnote-of notes (car n))]) (or (not f) (not (eq? (footnote-mark f) (car n))) (not (footnote-cited f))))) its-notes))
    (define all (append (if (and (null? before) (pair? its-notes)) '() (list (inlines before plain (room at))))
                        (for/list ([n (in-list others)])
                          (define f (footnote-of notes (car n)))
                          (list (if f (raised-number f) (words->run (written (car n)))) (words->run " ") (inlines (cdr n) plain (room at))))))
    (for/list ([content (in-list all)] [i (in-naturals)]) (paragraph (if (zero? i) at (without-mark at)) content)))
  (define their-notes (and template? (part-root "footnotes")))        ; the lines above the notes are in it, too
  (define first-note (add1 (apply max 0 (numbers-of their-notes 'w:footnote 'w:id))))
  (define (notes-part)
    (define (line-of id kind mark) (e 'w:footnote #:at (list (cons 'w:type kind) (cons 'w:id id)) (e 'w:p (e 'w:r (e mark)))))
    (set! in-footnote? #t)
    (define new
      (for/list ([f (in-list (reverse cited))] [id (in-naturals first-note)])
        (e 'w:footnote #:at (list (cons 'w:id id))
           (e 'w:p (e 'w:pPr (val 'w:pStyle (styled "FootnoteText")))
              (e 'w:r (e 'w:rPr (val 'w:rStyle (styled "FootnoteReference"))) (e 'w:footnoteRef))
              (words->run " ") (inlines (footnote-words f) plain most-wide)))))
    (if their-notes
        (struct-copy x their-notes [kids (append (x-kids their-notes) new)])
        (e 'w:footnotes #:at (list (cons 'xmlns:w word-space)) (line-of -1 "separator" 'w:separator) (line-of 0 "continuationSeparator" 'w:continuationSeparator) new)))

  ;; ---- inlines
  (define (written i) (substring source (md:inline-start i) (md:inline-end i)))
  (define (linked target l make)         ; make: letters -> runs
    (define address (web-address target))
    (define heading (and (not address) (regexp-match? #rx"^#." target) (heading-named (with-handlers ([exn:fail? (lambda (_) "")]) (percent-decoded (substring target 1))))))
    (define blue (struct-copy letters l [link? #t]))
    (cond [(letters-link? l) (make l)]             ; a link has no other in it
          [(and in-footnote? address)              ; a footnote's links would need a list of addresses of their own
           (define its (make blue))
           (list its (if (equal? (string-append* (map x-text (filter x? (flatten (list its))))) target) '() (words->run (format " (~a)" target) l)))]
          [address (e 'w:hyperlink #:at (list (cons 'r:id (address-id address)) '(w:history . "1")) (make blue))]
          [heading (e 'w:hyperlink #:at (list (cons 'w:anchor heading) '(w:history . "1")) (make blue))]
          [else (make l)]))
  (define (picture->run its about wide)
    (e 'w:r (run-items (picture-run (picture-id (word-picture-bytes its)) (cons (word-picture-width its) (word-picture-height its))
                                    #:most-wide wide #:most-high most-high #:about (writable about)))))
  (define (inlines is l wide)
    (for/list ([i (in-list (html-marks is written))])
      (define (within l children) (inlines children l wide))
      (cond
        [(html-mark? i) (within (struct-copy letters l [html (cons (html-mark-name i) (letters-html l))]) (html-mark-children i))]
        [(md:text? i) (words->run (md:text-value i) l)]
        [(md:soft-break? i) (words->run " " l)]
        [(md:hard-break? i) (words->run "\n" l)]
        [(md:strong? i) (within (struct-copy letters l [bold? #t]) (md:strong-children i))]
        [(md:emph? i) (within (struct-copy letters l [italic? #t]) (md:emph-children i))]
        [(md:strike? i) (within (struct-copy letters l [struck? #t]) (md:strike-children i))]
        [(md:code-span? i) (words->run (md:code-span-value i) (struct-copy letters l [code? #t]))]
        [(md:link? i) (linked (md:link-dest i) l (lambda (l) (if (null? (md:link-children i)) (words->run (md:link-dest i) l) (within l (md:link-children i)))))]
        [(md:wiki-link? i)
         (define-values (target heading) (values (md:wiki-link-target i) (md:wiki-link-heading i)))
         (define here? (string=? target ""))
         (define words (or (md:wiki-link-alias i) (cond [here? (or heading "")] [heading (string-append target "#" heading)] [else target])))
         (linked (if (and here? heading) (string-append "#" heading) "") l (lambda (l) (words->run words l)))]
        [(md:image? i)
         (define-values (target about) (values (md:image-dest i) (inlines->text (md:image-children i))))
         (define words (if (string=? about "") target about))
         (cond
           [(regexp-match? #px"^(?i:https?:)" target) (linked target l (lambda (l) (words->run words l)))]        ; nothing is fetched
           [in-footnote? (words->run (format "[Picture: ~a]" words) l)]
           [(picture target) => (lambda (its) (picture->run its about wide))]
           [else (set! missing (cons target missing))
                 (words->run (format "[Picture: ~a]" words) l)])]
        [(md:state-keyword? i) (words->run (md:state-keyword-keyword i) (struct-copy letters l [bold? #t]))]
        [(md:footnote-ref? i) (mark->run i l)]
        [(md:raw-html? i)
         (define its (written i))
         (cond [(regexp-match? #px"^<(?i:br)\\s*/?>$" its) (words->run "\n" l)] [(comment? its) #f] [else (words->run its l)])]
        [else (words->run (written i) l)])))       ; a tag, a date

  ;; ---- blocks
  (define (room at) (max least-wide (- most-wide (place-left at))))
  (define (deeper at) (min (+ (place-left at) step) (- most-wide least-wide)))
  ;; style: #f for that of the place
  (define (paragraph at content #:style [its-style #f] #:settings [settings '()] #:align [align #f])
    (define mark (place-mark at))
    (define in-list? (> (place-levels at) 0))
    (define left (place-left at))
    ;; a style says how far in it is, and the level of an item too, so that Word's own buttons can change it
    (define usual (cond [mark (* step (add1 (cdr mark)))] [(and (not its-style) (not in-list?) (place-quoted? at)) step] [else 0]))
    (define quote-line? (and (place-quoted? at) (or its-style in-list?)))
    (define its
      (filter values
              (list (let ([s (or its-style (cond [in-list? "ListParagraph"] [(place-quoted? at) "Quote"] [else #f]))]) (and s (val 'w:pStyle (styled s))))
                    (and mark (e 'w:numPr (val 'w:ilvl (cdr mark)) (val 'w:numId (car mark))))
                    (or (findf (lambda (s) (eq? (x-name s) 'w:pBdr)) settings) (and quote-line? (e 'w:pBdr (line 'w:left "BFBFBF" 18 8))))
                    (findf (lambda (s) (eq? (x-name s) 'w:spacing)) settings)
                    (and (not (= left usual)) (e 'w:ind #:at (append (list (cons 'w:left left)) (if mark (list (cons 'w:hanging step)) '()))))
                    (and in-list? (not its-style) (place-loose? at) (val 'w:contextualSpacing 0))
                    (and align (val 'w:jc (symbol->string align))))))
    (e 'w:p (and (pair? its) (e 'w:pPr its)) content))
  (define (without-mark at) (struct-copy place at [mark #f]))
  ;; One after another; the first has the mark of the item that they are in.
  (define (blocks bs at)
    (for/fold ([out '()] [at at] #:result (reverse out)) ([b (in-list bs)])
      (define its (block b at))
      (if (null? (flatten (list its))) (values out at) (values (cons its out) (without-mark at)))))
  ;; For what cannot have a mark itself, such as a table.
  (define (marked at make) (if (place-mark at) (list (paragraph at '()) (make (without-mark at))) (make at)))
  (define (code-paragraph at lines) (marked at (lambda (at) (paragraph at (words->run (string-join lines "\n")) #:style "Code"))))
  (define (lines-of ls) (for/list ([l (in-list ls)]) (string-append (make-string (third l) #\space) (string-trim (substring source (first l) (second l)) #px"[\r\n]+" #:left? #f))))
  (define (block b at)
    (cond
      [(md:heading? b)
       (define words (inlines (md:block-inlines b) plain (room at)))
       (define its (hash-ref bookmarks (slug (inlines->text (md:block-inlines b))) #f))
       (paragraph at #:style (format "Heading~a" (md:heading-level b))
                  (if (and its (eq? (cdr its) b))
                      (list (e 'w:bookmarkStart #:at (list (cons 'w:id (car its)) (cons 'w:name (bookmark-name (car its))))) words (e 'w:bookmarkEnd #:at (list (cons 'w:id (car its)))))
                      words))]
      [(md:paragraph? b) (paragraphs (md:block-inlines b) at)]
      [(md:code-block? b) (code-paragraph at (lines-of (md:code-block-lines b)))]
      [(md:html-block? b)
       (define its (lines-of (md:html-block-lines b)))
       (if (comment? (string-join its "\n")) '() (code-paragraph at its))]
      [(md:thematic-break? b) (marked at (lambda (at) (paragraph at '() #:settings (list (e 'w:pBdr (line 'w:bottom "A6A6A6" 6 1)) (e 'w:spacing #:at '((w:before . 0) (w:after . 240)))))))]
      [(md:block-quote? b) (marked at (lambda (at) (blocks (md:block-quote-children b) (struct-copy place at [left (deeper at)] [quoted? #t]))))]
      [(md:list-block? b) (marked at (lambda (at) (let ([its (list-of b at)]) (if (zero? (place-levels at)) (with-room-after its) its))))]
      [(md:table? b) (marked at (lambda (at) (table b at)))]
      [else '()]))                       ; the fields at the top, and the targets of links

  (define (list-of b at)
    (define level (min last-level (place-levels at)))
    (define ordered? (md:list-block-ordered? b))
    (define number (and ordered? (new-list! (if (equal? (format "~a" (md:list-block-delimiter b)) ")") ")" ".") level (md:list-block-start-number b))))
    (for/list ([i (in-list (md:list-block-children b))])
      (define task (md:list-item-task i))
      (define its (place (deeper at) (add1 (place-levels at)) (place-quoted? at) (not (md:list-block-tight? b)) (cons (or number (+ first-list (mark-number (or task 'bullet)))) level)))
      (define its-blocks (blocks (md:list-item-children i) its))
      (define all (if (null? its-blocks) (list (paragraph its '())) its-blocks))
      (if (and number task) (with-words-first (string-append (box-of task) " ") all) all)))
  ;; Two lists after each other, whose items stand close, are still two.
  (define (with-room-after its)
    (define all (flatten its))
    (define (open-up p)
      (struct-copy x p [kids (for/list ([k (in-list (x-kids p))])
                               (if (and (eq? (x-name k) 'w:pPr) (not (x-kid k 'w:contextualSpacing)) (equal? (styled "ListParagraph") (let ([s (x-kid k 'w:pStyle)]) (and s (x-attr s 'w:val)))))
                                   (struct-copy x k [kids (append (x-kids k) (list (val 'w:contextualSpacing 0)))])
                                   k))]))
    (append (drop-right all 1) (list (open-up (last all)))))
  ;; The box of a task in a numbered list comes after its number.
  (define (with-words-first words all)
    (define-values (its others) (let ([flat (flatten all)]) (values (first flat) (rest flat))))
    (define-values (settings content) (partition (lambda (k) (eq? (x-name k) 'w:pPr)) (x-kids its)))
    (cons (struct-copy x its [kids (append settings (list (words->run words)) content)]) others))

  (define (table b at)
    (define head (md:table-head b))
    (define rows (cons head (md:table-rows b)))
    (cond
      [(> (length head) most-columns) (code-paragraph at (regexp-split #rx"\r?\n" (string-trim (substring source (md:block-start b) (md:block-end b)) #:left? #f)))]
      [else
       ;; as wide as what is in it where there is room, and else each column by how much it has, but no word is broken for it when there is room for all of them. A template's letters
       ;; can be of any width
       (define letter-wide (if template? 180 135))
       (define (wide-by lengths) (for/list ([i (in-range (length head))]) (+ 216 (* letter-wide (for/fold ([most 3]) ([row (in-list rows)]) (max most (lengths (inlines->text (md:block-inlines (list-ref row i))))))))))
       (define wanted (wide-by (lambda (words) (min 60 (string-length words)))))
       (define least (for/list ([w (in-list wanted)] [l (in-list (wide-by (lambda (words) (apply max 0 (map string-length (string-split words))))))]) (min w l)))
       (define-values (space all-wanted all-least) (values (room at) (apply + wanted) (apply + least)))
       (define widths
         (cond [(<= all-wanted space) wanted]
               [(< all-least space) (for/list ([w (in-list wanted)] [l (in-list least)]) (floor (+ l (* (- w l) (/ (- space all-least) (- all-wanted all-least))))))]
               [else (for/list ([w (in-list wanted)]) (max 1 (floor (* w (/ space all-wanted)))))]))
       (define (cell c wide align head?)
         (e 'w:tc (e 'w:tcPr (e 'w:tcW #:at (list (cons 'w:w wide) '(w:type . "dxa"))) (and head? shade))
            (paragraph outermost (inlines (md:block-inlines c) (if head? (struct-copy letters plain [bold? #t]) plain) (max 360 (- wide 216))) #:style "TableText" #:align align)))
       (list
        (e 'w:tbl
           (e 'w:tblPr (val 'w:tblStyle (styled "TableGrid")) (e 'w:tblW #:at (list (cons 'w:w (apply + widths)) '(w:type . "dxa")))
              (and (> (place-left at) 0) (e 'w:tblInd #:at (list (cons 'w:w (place-left at)) '(w:type . "dxa")))))
           (e 'w:tblGrid (for/list ([w (in-list widths)]) (e 'w:gridCol #:at (list (cons 'w:w w)))))
           (for/list ([row (in-list rows)] [n (in-naturals)])
             (define head? (zero? n))
             (e 'w:tr (e 'w:trPr (e 'w:cantSplit) (and head? (e 'w:tblHeader)))
                (for/list ([c (in-list row)] [w (in-list widths)] [align (in-list (md:table-alignments b))]) (cell c w align head?)))))
        ;; two tables with nothing between them are one, and the last thing in a document is a paragraph
        (e 'w:p (e 'w:pPr (e 'w:spacing #:at '((w:before . 0) (w:after . 0) (w:line . 160) (w:lineRule . "exact"))))))]))

  ;; ---- all of it
  (define body
    (flatten
     (for/list ([b (in-list (md:document-children doc))])
       (define its (drawn b))
       (cond [(pair? its) (paragraph outermost (picture->run (car its) (cdr its) most-wide))]
             [(string? its) (paragraph outermost (words->run its (struct-copy letters plain [italic? #t])))]
             [else (block b outermost)]))))
  (define usual-spaces (list (cons 'xmlns:w word-space) (cons 'xmlns:r relation-space)))
  (define its-root (and template? (xdoc-root (package-xdoc (docx-pkg new) (docx-main new)))))
  (define spaces                  ; the section is a template's, and may use its names
    (let ([theirs (if its-root (x-attrs its-root) '())]) (append (filter (lambda (a) (not (assq (car a) theirs))) usual-spaces) theirs)))
  (define document
    (e 'w:document #:at spaces
       (and its-root (x-kid its-root 'w:background))
       (e 'w:body (if (null? body) (e 'w:p) body) section)))
  (define its-title (or (let ([fields (findf md:front-matter? (md:document-children doc))])
                          (define t (and fields (assoc "title" (filter pair? (md:front-matter-fields fields)))))
                          (and t (string? (cdr t)) (cdr t)))
                        title))
  (define main (docx-main so-far))
  (define (root r) (xdoc 'utf-8 "version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"" "\r\n" '() r '()))
  (define (add p name r) (package-with-part p main (or (part-named name) (string-append "word/" name ".xml")) (root r) (string-append relation-space "/" name) (string-append content-space name "+xml")))
  (define-values (looks lists) (numbering (reverse numbered) first-kind first-list))
  (define with-text (let ([p (package-set (docx-pkg so-far) main (root document))]) (if template? (as-document p main) p)))
  (define with-styles (add with-text "styles" all-styles))
  (define with-lists (add with-styles "numbering" (numbering-with its-numbering looks lists)))
  (define with-notes (if (null? cited) with-lists (add with-lists "footnotes" (notes-part))))
  (define with-parts (if (part-root "settings") with-notes (add with-notes "settings" settings)))
  (define with-title
    (if (or its-title template?)      ; not the title and the author of the template
        (package-with-part with-parts "" "docProps/core.xml"
                           (root (e 'cp:coreProperties #:at '((xmlns:cp . "http://schemas.openxmlformats.org/package/2006/metadata/core-properties") (xmlns:dc . "http://purl.org/dc/elements/1.1/"))
                                    (and its-title (e 'dc:title (writable its-title)))))
                           "http://schemas.openxmlformats.org/package/2006/relationships/metadata/core-properties" "application/vnd.openxmlformats-package.core-properties+xml")
        with-parts))
  (define all-of-it (with-addresses with-title main addresses))
  ;; without what only the text of the template used, such as its pictures
  (values (package->bytes (if template? (docx-pkg (without-leftovers (open-docx all-of-it))) all-of-it)) (remove-duplicates (reverse missing))))

(define (with-addresses p main addresses)
  (define name (rels-name main))
  (define xd (package-xdoc p name))
  (define new (for/list ([(address id) (in-hash addresses)])
                (e 'Relationship #:at (list (cons 'Id id) (cons 'Type (string-append relation-space "/hyperlink")) (cons 'Target address) '(TargetMode . "External")))))
  (package-set p name (struct-copy xdoc xd [root (struct-copy x (xdoc-root xd) [kids (append (x-kids (xdoc-root xd)) new)])])))
(define (percent-decoded s)
  (define (byte m) (bytes (string->number (bytes->string/latin-1 (subbytes m 1)) 16)))
  (bytes->string/utf-8 (regexp-replace* #px#"%[0-9A-Fa-f]{2}" (string->bytes/utf-8 s) byte) #\uFFFD))
