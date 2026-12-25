#lang racket/base
;; What else of a workbook names cells, when rows or columns of a sheet move: the bytes of its parts with the places that they are at then. All that
;; is not such a name stays as it is written.
;;
;; moved gives, for a first and a last number from 0, those that they have then, or #f when none is left. It raises exn:fail:user for a range that comes apart.
(require racket/contract/base racket/list racket/string (only-in "formula.rkt" letters->column) "references.rkt" "sheet-xml.rkt")
(define axis/c (or/c 'row 'column))
(define moved/c (-> exact-nonnegative-integer? exact-nonnegative-integer? (or/c #f (cons/c exact-nonnegative-integer? exact-nonnegative-integer?))))
(provide
 (contract-out
  [around-moved (-> bytes? axis/c moved/c string? bytes?)]                 ; what is round the rows in the sheet's own part, whose name is given
  [formulas-moved (-> bytes? string? boolean? axis/c moved/c bytes?)]      ; in charts and among the workbook's names; own?: whether it is about the sheet itself
  [ranges-moved (-> bytes? axis/c moved/c bytes?)]                         ; in ref and sqref, as tables and comments have
  [anchors-moved (-> bytes? axis/c moved/c bytes?)]                        ; of a drawing
  [notes-moved (-> bytes? axis/c moved/c bytes?)]                          ; of the boxes that show comments
  [cells-traded (-> bytes? (-> exact-nonnegative-integer? exact-nonnegative-integer? exact-nonnegative-integer?) bytes?)]
  [others-moved (-> bytes? axis/c moved/c string? bytes?)]                 ; the rules and conditions of another sheet, which name cells of this one
  [table-moved (-> bytes? string? boolean? axis/c moved/c bytes?)]         ; an Excel table: own? when it is on the sheet
  [columns-rearranged (-> bytes? (-> exact-nonnegative-integer? (or/c #f exact-nonnegative-integer?)) bytes?)]      ; the widths: which column stands at each place now
  ;; What stands before a sheet's rows, with other widths, in characters, for some columns; and which have them. Those whose width a person has set stay
  ;; as they are, but with all?.
  [columns-widened (-> bytes? bytes? (hash/c exact-nonnegative-integer? real?) boolean? (values bytes? (listof exact-nonnegative-integer?)))]
  [columns-hidden (-> bytes? bytes? (-> exact-nonnegative-integer? any/c) real? bytes?)]      ; the same with these columns hidden and no others. usual: the width of one that has none
  [formulas-changed (-> bytes? (-> string? string?) bytes?)]              ; every formula in a part
  [sheet-renamed (-> bytes? string? string? bytes?)]                       ; any part that names a sheet, with its new name there
  [pivot-source-moved (-> bytes? string? axis/c moved/c bytes?)]))

(define (text-of b) (bytes->string/utf-8 b #\?))
(define gone #"#GONE")

(define (list-moved all axis moved)      ; "A1:B2 D4"
  (string-join (filter values (for/list ([r (in-list (string-split all))]) (range-after r axis moved))) " "))
(define (ranges-moved bs axis moved)
  (define marked
    (regexp-replace* #px#"(\\s(?:ref|sqref|activeCell|topLeftCell)=)(?:\"([^\"]*)\"|'([^']*)')" bs
                     (lambda (_all name a b)
                       (define now (list-moved (text-of (or a b)) axis moved))
                       (bytes-append name #"\"" (if (string=? now "") gone (string->bytes/utf-8 now)) #"\""))))
  ;; one whose cells are gone goes too, but what says where somebody looked
  (define without
    (regexp-replace* #px#"(?s:<((?:[^:<> /]+:)?(?:mergeCell|hyperlink|conditionalFormatting|dataValidation|ignoredError|protectedRange|sortState|autoFilter|comment|threadedComment|sortCondition))(?=\\s)[^>]*?\\s(?:ref|sqref)=\"#GONE\"[^>]*(?:(?<=/)>|>.*?</\\1>))"
                     marked #""))
  (define tidy (regexp-replace* #px#"\\s(?:ref|sqref|activeCell|topLeftCell)=\"#GONE\"" without #""))
  (define counted (recounted (recounted tidy #"mergeCells" #"mergeCell") #"dataValidations" #"dataValidation"))
  ;; those without a count, which may not be empty either
  (regexp-replace* #px#"<((?:[^:<> /]+:)?(?:hyperlinks|protectedRanges|ignoredErrors))(?:\\s[^>]*)?>\\s*</\\1>" counted #""))
;; A list's count, and no list when it is empty.
(define (recounted bs list-name name)
  (regexp-replace (byte-pregexp (bytes-append #"(?s:(<(?:[^:<> /]+:)?" list-name #")((?:\\s[^>]*)?)>(.*?)</(?:[^:<> /]+:)?" list-name #">)")) bs
                  (lambda (all open attributes inside)
                    (define n (length (regexp-match-positions* (byte-pregexp (bytes-append #"<(?:[^:<> /]+:)?" name #"[\\s/>]")) inside)))
                    (define count (regexp-replace #px#"\\scount=\"[^\"]*\"" attributes (string->bytes/latin-1 (format " count=\"~a\"" n))))
                    (if (zero? n) #"" (bytes-append open count (subbytes all (+ (bytes-length open) (bytes-length attributes))))))))

(define (elements-changed bs names change)      ; the text in each of these elements that has no others in it
  (regexp-replace* (byte-pregexp (bytes-append #"(<((?:[^:<> /]+:)?(?:" names #"))(?:\\s[^>]*)?(?<!/)>)([^<]*)(</\\2>)")) bs
                   (lambda (_all open _name inside close) (bytes-append open (string->bytes/utf-8 (escaped (change (unescaped (text-of inside))))) close))))
(define (formulas-moved bs sheet own? axis moved) (elements-changed bs #"f|definedName" (lambda (f) (formula-after f sheet own? axis moved))))

(define rule-formulas #"formula|formula1|formula2|xm:f")
(define (others-moved bs axis moved sheet) (elements-changed bs rule-formulas (lambda (f) (formula-after f sheet #f axis moved))))
(define (table-moved bs sheet own? axis moved)
  (define with-formulas (elements-changed bs #"calculatedColumnFormula|totalsRowFormula" (lambda (f) (formula-after f sheet own? axis moved))))
  (if own? (ranges-moved with-formulas axis moved) with-formulas))
(define (around-moved bs axis moved sheet)
  (define (formula f) (formula-after f sheet #t axis moved))
  (define with-formulas (elements-changed bs rule-formulas formula))
  (define with-lists (elements-changed with-formulas #"xm:sqref" (lambda (all) (let ([now (list-moved all axis moved)]) (if (string=? now "") "#GONE" now)))))
  ;; what newer versions say of conditions, for cells that are gone
  (define without (regexp-replace* #px#"(?s:<(x14:(?:conditionalFormatting|dataValidation))(?=[\\s>])(?:(?!</\\1>).)*<xm:sqref>#GONE</xm:sqref>.*?</\\1>)" with-lists #""))
  (breaks-moved (ranges-moved (if (eq? axis 'column) (filter-columns-moved without moved) without) axis moved) axis moved))
;; A filter counts its columns from its first one.
(define (filter-columns-moved bs moved)
  (regexp-replace* #px#"(?s:<((?:[^:<> /]+:)?autoFilter)(?=\\s)[^>]*?\\sref=[\"'][$]?([A-Za-z]+)[$]?[0-9]+(?::[$]?([A-Za-z]+)[$]?[0-9]+)?[\"'][^>]*(?<!/)>.*?</\\1>)" bs
                   (lambda (all _name first last)
                     (define (number b) (letters->column (string-upcase (text-of b))))
                     (define left (number first))
                     (define now (moved left (if last (number last) left)))
                     (regexp-replace* #px#"(?s:<((?:[^:<> /]+:)?filterColumn)(?=\\s)([^>]*?\\scolId=[\"'])([0-9]+)([^>]*(?:(?<=/)>|>.*?</\\1>)))" all
                                      (lambda (_all name before id after)
                                        (define c (+ left (string->number (text-of id))))
                                        (define to (and now (moved c c)))
                                        (if to (bytes-append #"<" name before (string->bytes/latin-1 (number->string (- (car to) (car now)))) after) #""))))))
(define (breaks-moved bs axis moved)
  (regexp-replace (byte-pregexp (bytes-append #"(?s:<(?:[^:<> /]+:)?" (if (eq? axis 'row) #"rowBreaks" #"colBreaks") #"[\\s>].*?</[^>]*Breaks>)")) bs
                  (lambda (all)
                    (regexp-replace* #px#"(<(?:[^:<> /]+:)?brk\\s[^>]*?\\bid=\")([0-9]+)\"" all
                                     (lambda (_all before id)
                                       (define n (string->number (text-of id)))
                                       (define now (if (zero? n) '(0 . 0) (moved (sub1 n) (sub1 n))))
                                       (bytes-append before (string->bytes/latin-1 (number->string (if now (add1 (cdr now)) n))) #"\""))))))

(define (anchors-moved bs axis moved)
  (define name (if (eq? axis 'row) #"row" #"col"))
  (define (number-in all) (string->number (text-of all)))
  (define end (byte-pregexp (bytes-append #"(<(?:[^:<> /]+:)?" name #">)\\s*([0-9]+)\\s*(</)")))
  (define (at bs) (let ([m (regexp-match end bs)]) (and m (number-in (caddr m)))))
  (define (put bs n) (regexp-replace end bs (lambda (_all open _n close) (bytes-append open (string->bytes/latin-1 (number->string n)) close))))
  (define from-to #px#"(?s:(<((?:[^:<> /]+:)?)from>.*?</\\2from>)(\\s*)((?:<\\2to>.*?</\\2to>)?))")
  (regexp-replace* from-to bs
                   (lambda (all from _prefix space to)
                     (define-values (a b) (values (at from) (and (not (equal? to #"")) (at to))))
                     (define now (and a (moved a (max a (or b a)))))
                     (cond [now (bytes-append (put from (car now)) space (if b (put to (cdr now)) to))]
                           [a       ; its cells are gone: it stays, at the first place that is left
                            (define left (let next ([i a]) (cond [(moved i i) => car] [else (next (add1 i))])))
                            (bytes-append (put from left) space (if b (put to (+ left (- b a))) to))]
                           [else all]))))
(define (notes-moved bs axis moved)
  (define number (if (eq? axis 'row) #px#"<x:Row>\\s*([0-9]+)\\s*<" #px#"<x:Column>\\s*([0-9]+)\\s*<"))
  (define (gone? shape) (let* ([m (regexp-match number shape)] [n (and m (string->number (bytes->string/latin-1 (cadr m))))]) (and n (not (moved n n)))))
  (define (now shape)
    (define m (regexp-match number shape))
    (define n (and m (string->number (bytes->string/latin-1 (cadr m)))))
    (cond [n (define by (- (car (moved n n)) n))
             (if (eq? axis 'row) (box-moved shape by 0) (box-moved shape 0 by))]
          [else shape]))
  (regexp-replace* shape-rx bs (lambda (all _name) (if (gone? all) #"" (now all)))))
(define shape-rx #px#"(?s:<((?:[^:<> /]+:)?shape)(?=\\s)[^>]*>.*?</\\1>)")
;; The box of a comment whose cell goes so many rows and columns on. Its anchor is a column, how far into it, a row, how far into it, and the same for its end.
(define (box-moved shape rows columns)
  (define (by name n) (lambda (bs) (elements-changed bs name (lambda (s) (let ([old (string->number (string-trim s))]) (if old (number->string (+ old n)) s))))))
  (define (anchor s)
    (define all (map string->number (map string-trim (string-split s ","))))
    (if (and (= (length all) 8) (andmap exact-integer? all))
        (string-join (for/list ([x (in-list all)] [n (in-list (list columns 0 rows 0 columns 0 rows 0))]) (number->string (max 0 (+ x n)))) ", ")
        s))
  (elements-changed ((by #"x:Column" columns) ((by #"x:Row" rows) shape)) #"x:Anchor" anchor))

;; Comments, their boxes and links of single cells, when cells trade places: to gives, for a row and a column, the row of now.
(define (cells-traded bs to)
  (define (ref-now r)
    (define m (regexp-match #px"^([A-Z]+)([0-9]+)$" r))
    (define-values (row column) (if m (values (sub1 (string->number (caddr m))) (letters->column (cadr m))) (values #f #f)))
    (if m (string-append (cadr m) (number->string (add1 (to row column)))) r))
  (define with-refs
    (regexp-replace* #px#"(<(?:[^:<> /]+:)?(?:comment|threadedComment|hyperlink)\\s(?:[^>]*?\\s)?ref=\")([^\"]*)\"" bs
                     (lambda (_all before r) (bytes-append before (string->bytes/utf-8 (ref-now (text-of r))) #"\""))))
  (define (number-in shape rx) (let ([m (regexp-match rx shape)]) (and m (string->number (bytes->string/latin-1 (cadr m))))))
  (regexp-replace* shape-rx with-refs
                   (lambda (all _name)
                     (define-values (row column) (values (number-in all #px#"<x:Row>\\s*([0-9]+)\\s*<") (number-in all #px#"<x:Column>\\s*([0-9]+)\\s*<")))
                     (if (and row column) (box-moved all (- (to row column) row) 0) all))))

(define last-column 16384)
(define cols-rx #px#"(?s:<((?:[^:<> /]+:)?)cols>(.*?)</\\1cols>)")
(define (columns-rearranged bs which) (columns-with bs (lambda (place old) (let ([from (which place)]) (and from (< from last-column) (vector-ref old from))))))
(define (with-list-of-columns head prefix)      ; it is the last thing before the rows
  (if (regexp-match? cols-rx head)
      head
      (regexp-replace #px#"<(?:[^:<> /]+:)?sheetData[^<>]*>\\s*$" head (lambda (rows) (bytes-append #"<" prefix #"cols></" prefix #"cols>" rows)))))
(define (columns-hidden head prefix hide? usual)
  (define (with-attribute e text) (regexp-replace #px#"^<[^ \t\r\n/>]+" e (lambda (all) (bytes-append all text))))
  (define width (string->bytes/latin-1 (format " width=\"~a\"" usual)))
  (columns-with (with-list-of-columns head prefix)
                (lambda (place old)
                  (define its (vector-ref old place))
                  (define hidden? (hide? place))
                  (cond
                    [(not (or its hidden?)) #f]
                    [else
                     (define plain (regexp-replace* #px#"\\s(?:hidden=(?:\"[^\"]*\"|'[^']*')|width=[\"']0(?:[.]0*)?[\"'])" (or its (bytes-append #"<" prefix #"col/>")) #""))
                     (define wide (if (regexp-match? #px#"\\swidth=" plain) plain (with-attribute plain width)))
                     (if hidden? (with-attribute wide #" hidden=\"1\"") wide)]))))
(define (columns-widened head prefix wanted all?)
  (define wider '())
  (define now
    (columns-with (with-list-of-columns head prefix)
                  (lambda (place old)
                    (define its (vector-ref old place))
                    (define w (hash-ref wanted place #f))
                    (cond
                      [(or (not w) (and (not all?) its (regexp-match? #rx#"customWidth=[\"'](1|true)[\"']" its))) its]
                      [else
                       (set! wider (cons place wider))
                       (define rest (regexp-replace* #px#"\\s(?:width|customWidth)=(?:\"[^\"]*\"|'[^']*')" (or its (bytes-append #"<" prefix #"col/>")) #""))
                       (regexp-replace #px#"^<[^ \t\r\n/>]+" rest (lambda (all) (bytes-append all (string->bytes/latin-1 (format " width=\"~a\" customWidth=\"1\"" w)))))]))))
  (values (if (null? wider) head now) wider))
;; now: given a place and a vector of the elements that there are, for each column its own or #f, the element that belongs there. Each is an empty element there,
;; also where the file has an end tag after it.
(define (columns-with bs now-at)
  (regexp-replace cols-rx bs
                  (lambda (_all prefix inside)
                    (define old (make-vector last-column #f))
                    (for ([e (in-list (regexp-match* #px#"<(?:[^:<> /]+:)?col\\s[^>]*>" inside))])
                      (define (number name) (let ([m (regexp-match (byte-pregexp (bytes-append #"\\s" name #"=[\"']([0-9]+)[\"']")) e)]) (and m (string->number (text-of (cadr m))))))
                      (define rest (regexp-replace #px#"\\s*/?>$" (regexp-replace* #px#"\\s(?:min|max)=(?:\"[^\"]*\"|'[^']*')" e #"") #"/>"))
                      (when (and (number #"min") (number #"max"))
                        (for ([c (in-range (max 0 (sub1 (number #"min"))) (min last-column (number #"max")))]) (vector-set! old c rest))))
                    (define (now c) (now-at c old))
                    (define groups
                      (let next ([c 0] [out '()])
                        (cond [(>= c last-column) (reverse out)]
                              [else (define its (now c))
                                    (define end (let to ([e c]) (if (and (< e last-column) (equal? (now e) its)) (to (add1 e)) e)))
                                    (next end (if its (cons (list (add1 c) end its) out) out))])))
                    (if (null? groups)
                        #""
                        (bytes-append #"<" prefix #"cols>"
                                      (apply bytes-append (for/list ([g (in-list groups)])
                                                            (regexp-replace #px#"^<[^ \t\r\n/>]+" (third g)
                                                                            (lambda (all) (bytes-append all (string->bytes/latin-1 (format " min=\"~a\" max=\"~a\"" (first g) (second g))))))))
                                      #"</" prefix #"cols>")))))

(define (formulas-changed bs change) (elements-changed bs #"f|formula|formula1|formula2|xm:f|definedName|calculatedColumnFormula|totalsRowFormula" change))
(define (sheet-renamed bs old new)
  (define (now f) (formula-renamed f old new))
  (define with-formulas (formulas-changed bs now))
  (define (attribute-changed bs in change)      ; in: the element's start up to the quote
    (regexp-replace* in bs (lambda (_all before value) (bytes-append before (string->bytes/utf-8 (escaped (change (unescaped (text-of value))))) #"\""))))
  (attribute-changed (attribute-changed with-formulas #px#"(<(?:[^:<> /]+:)?hyperlink\\s[^>]*?\\blocation=\")([^\"]*)\"" now)
                     #px#"(<(?:[^:<> /]+:)?worksheetSource\\s[^>]*?\\bsheet=\")([^\"]*)\"" (lambda (name) (if (string-ci=? name old) new name))))

(define (pivot-source-moved bs sheet axis moved)
  (regexp-replace* #px#"<(?:[^:<> /]+:)?worksheetSource\\s[^>]*>" bs
                   (lambda (all)
                     (define m (regexp-match #px#"\\ssheet=\"([^\"]*)\"" all))
                     (if (and m (string-ci=? (unescaped (text-of (cadr m))) sheet)) (ranges-moved all axis moved) all))))
