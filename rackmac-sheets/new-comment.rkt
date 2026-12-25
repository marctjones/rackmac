#lang racket/base
;; What a person says at a cell of an Excel file, in the bytes of its parts. A new comment is a note, which every version of Excel and LibreOffice show; an answer
;; to a note stands in it, as people write them there, and an answer in a thread of Excel 365 is one of the thread, and stands in the note for older programs too.
(require racket/contract/base racket/list racket/string file/sha1 (only-in "formula.rkt" column->letters letters->column) (only-in "sheet-xml.rkt" escaped))
(define index/c exact-nonnegative-integer?)
(provide
 (contract-out
  [empty-comments bytes?]                                              ; parts without anything in them yet
  [empty-boxes bytes?]
  [comments-with (-> bytes? index/c index/c string? string? bytes?)]   ; a part of notes with one more: the cell, who, and what
  [comments-answered (-> bytes? index/c index/c string? string? bytes?)]       ; with more said in the note of a cell
  [boxes-with (-> bytes? index/c index/c index/c bytes?)]              ; the boxes that show the notes, with one more; sheet: its number, from 0
  [thread-with (-> bytes? index/c index/c string? string? string? (or/c #f bytes?))]   ; a part of threads with an answer to the one at a cell: the person's id, when, and what; #f without one
  [people-with (-> bytes? string? (values bytes? string?))]            ; the part of people with this one, and the person's id there
  [guid (-> string? string?)]))                                        ; the same for the same text

(define utf-8 string->bytes/utf-8)
(define start "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>\n")
(define (guid s)
  (define h (string-upcase (sha1 (open-input-bytes (utf-8 s)))))
  (format "{~a-~a-~a-~a-~a}" (substring h 0 8) (substring h 8 12) (substring h 12 16) (substring h 16 20) (substring h 20 32)))
(define (place r c) (string-append (column->letters c) (number->string (add1 r))))

(define empty-comments (utf-8 (string-append start "<comments xmlns=\"http://schemas.openxmlformats.org/spreadsheetml/2006/main\"><authors></authors><commentList></commentList></comments>")))
(define empty-boxes
  (utf-8 "<xml xmlns:v=\"urn:schemas-microsoft-com:vml\" xmlns:o=\"urn:schemas-microsoft-com:office:office\" xmlns:x=\"urn:schemas-microsoft-com:office:excel\"></xml>"))

(define (prefix-of bs) (let ([m (regexp-match #px#"<([^:<>\\s/]+:)?(?:comments|ThreadedComments|personList)[\\s>/]" bs)]) (or (and m (cadr m)) #"")))
;; A list that may be written as an empty element, opened.
(define (opened bs name) (regexp-replace (byte-pregexp (bytes-append #"<((?:[^:<>\\s/]+:)?" name #")((?:\\s[^>]*)?)/>")) bs #"<\\1\\2></\\1>"))
(define (before-end bs name more) (regexp-replace (byte-pregexp (bytes-append #"</(?:[^:<>\\s/]+:)?" name #"\\s*>")) bs (lambda (end) (bytes-append more end))))

(define (runs p author text more?)
  (define (run look words) (bytes-append #"<" p #"r><" p #"rPr>" (if look (bytes-append #"<" p #"b/>") #"") #"<" p #"sz val=\"9\"/></" p #"rPr><" p #"t xml:space=\"preserve\">" (utf-8 (escaped words)) #"</" p #"t></" p #"r>"))
  (define before (if more? "\n\n" ""))
  (if (string=? author "")
      (run #f (string-append before text))
      (bytes-append (run #t (string-append before author ":")) (run #f (string-append "\n" text)))))

(define comment-rx #px#"(?s:<((?:[^:<>\\s/]+:)?comment)(?=\\s)[^>]*>.*?</\\1>)")
(define (cell-of element)
  (define m (regexp-match #px#"\\sref=[\"']([A-Za-z]+)([0-9]+)[\"']" element))
  (and m (cons (sub1 (string->number (bytes->string/latin-1 (caddr m)))) (letters->column (string-upcase (bytes->string/latin-1 (cadr m)))))))
(define (after? a b) (or (> (car a) (car b)) (and (= (car a) (car b)) (> (cdr a) (cdr b)))))

(define (comments-with bs row column author text)
  (define p (prefix-of bs))
  (define ready (opened (opened bs #"authors") #"commentList"))
  (define authors (regexp-match* #px#"(?s:<(?:[^:<>\\s/]+:)?author(?:\\s[^>]*)?(?:(?<=/)>|>(.*?)</(?:[^:<>\\s/]+:)?author>))" ready #:match-select cadr))
  (define known (index-of authors (utf-8 (escaped author))))
  (define with-author (if known ready (before-end ready #"authors" (bytes-append #"<" p #"author>" (utf-8 (escaped author)) #"</" p #"author>"))))
  (define new (bytes-append #"<" p #"comment ref=\"" (utf-8 (place row column)) #"\" authorId=\"" (utf-8 (number->string (or known (length authors)))) #"\"><" p #"text>" (runs p author text #f) #"</" p #"text></" p #"comment>"))
  ;; in the order of the cells
  (define next (for/first ([at (in-list (regexp-match-positions* comment-rx with-author))] #:when (let ([its (cell-of (subbytes with-author (car at) (cdr at)))]) (and its (after? its (cons row column))))) (car at)))
  (if next (bytes-append (subbytes with-author 0 next) new (subbytes with-author next)) (before-end with-author #"commentList" new)))

(define (comments-answered bs row column author text)
  (define p (prefix-of bs))
  (regexp-replace* comment-rx bs
                   (lambda (all _name)
                     (cond
                       [(not (equal? (cell-of all) (cons row column))) all]
                       [else
                        ;; plain words may not stand beside runs
                        (define in-runs (regexp-replace #px#"(?s:(<(?:[^:<>\\s/]+:)?text(?:\\s[^>]*)?>\\s*)(<((?:[^:<>\\s/]+:)?)t(?:\\s[^>]*)?>.*?</\\3t>))" all
                                                        (lambda (_all open words p) (bytes-append open #"<" p #"r>" words #"</" p #"r>"))))
                        (before-end (opened in-runs #"text") #"text" (runs p author text #t))]))))

;; ---- the boxes --------------------------------------------------------------------------------------

(define box-kind
  #"<v:shapetype id=\"_x0000_t202\" coordsize=\"21600,21600\" o:spt=\"202\" path=\"m,l,21600r21600,l21600,xe\"><v:stroke joinstyle=\"miter\"/><v:path gradientshapeok=\"t\" o:connecttype=\"rect\"/></v:shapetype>")
(define (boxes-with bs row column sheet)
  (define ids (map (lambda (n) (string->number (bytes->string/latin-1 n))) (regexp-match* #px#"\\bid=[\"']_x0000_s([0-9]+)[\"']" bs #:match-select cadr)))
  (define id (if (null? ids) (+ 1 (* 1024 (add1 sheet))) (add1 (apply max ids))))
  (define box
    (string-append
     (format "<v:shape id=\"_x0000_s~a\" type=\"#_x0000_t202\" style=\"position:absolute;margin-left:80pt;margin-top:5pt;width:160pt;height:80pt;z-index:1;visibility:hidden\" fillcolor=\"#ffffe1\" o:insetmode=\"auto\">" id)
     "<v:fill color2=\"#ffffe1\"/><v:shadow on=\"t\" color=\"black\" obscured=\"t\"/><v:path o:connecttype=\"none\"/><v:textbox style=\"mso-direction-alt:auto\"><div style=\"text-align:left\"></div></v:textbox>"
     (format "<x:ClientData ObjectType=\"Note\"><x:MoveWithCells/><x:SizeWithCells/><x:Anchor>~a, 15, ~a, 2, ~a, 31, ~a, 1</x:Anchor><x:AutoFill>False</x:AutoFill><x:Row>~a</x:Row><x:Column>~a</x:Column></x:ClientData></v:shape>"
             (add1 column) row (+ column 4) (+ row 5) row column)))
  (before-end (opened bs #"xml") #"xml" (bytes-append (if (regexp-match? #rx#"id=[\"']_x0000_t202[\"']" bs) #"" box-kind) (utf-8 box))))

;; ---- threads ----------------------------------------------------------------------------------------

(define (thread-with bs row column person when text)
  (define all (regexp-match* #px#"(?s:<((?:[^:<>\\s/]+:)?threadedComment)(?=\\s)[^>]*>.*?</\\1>)" bs))
  (define first-one (findf (lambda (e) (and (equal? (cell-of e) (cons row column)) (not (regexp-match? #px#"^<[^>]*\\sparentId=" e)))) all))
  (define its (and first-one (regexp-match #px#"^<[^>]*?\\sid=[\"']([^\"']*)[\"']" first-one)))
  (and its
       (let ([p (prefix-of bs)])
         (before-end bs #"ThreadedComments"
                     (bytes-append #"<" p #"threadedComment ref=\"" (utf-8 (place row column)) #"\" dT=\"" (utf-8 when) #"\" personId=\"" (utf-8 person) #"\" id=\"" (utf-8 (guid (format "~s" (list row column person when text (length all)))))
                                   #"\" parentId=\"" (cadr its) #"\"><" p #"text>" (utf-8 (escaped text)) #"</" p #"text></" p #"threadedComment>")))))
(define (people-with bs name)
  (define (attribute e key) (let ([m (regexp-match (byte-pregexp (bytes-append #"\\s" key #"=[\"']([^\"']*)[\"']")) e)]) (and m (cadr m))))
  (define has (findf (lambda (e) (equal? (attribute e #"displayName") (utf-8 (escaped name)))) (regexp-match* #px#"<(?:[^:<>\\s/]+:)?person\\s[^>]*>" bs)))
  (define id (or (and has (attribute has #"id")) (utf-8 (guid name))))
  (define p (prefix-of bs))
  (values (if (and has (attribute has #"id"))
              bs
              (before-end (opened bs #"personList") #"personList"
                          (bytes-append #"<" p #"person displayName=\"" (utf-8 (escaped name)) #"\" id=\"" id #"\" userId=\"" (utf-8 (escaped name)) #"\" providerId=\"None\"/>")))
          (bytes->string/utf-8 id)))
