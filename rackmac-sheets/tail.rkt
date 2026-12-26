#lang racket/base
;; What follows the rows of a worksheet, in bytes: the standard gives its elements an order, and Excel refuses a file that has another.
(require racket/contract/base racket/list "scan.rkt" (only-in "sheet.rkt" merge-bottom merge-left merge-right merge-top merge?) (only-in "xlsx.rkt" parse-place) (only-in "part-xml.rkt" relationships-type) (only-in "formula.rkt" column->letters))
(provide
 (contract-out
  ;; prefix: of the elements' names. id: the relationship's.
  [tail-with-drawing (-> bytes? bytes? bytes? bytes?)]
  [tail-with-filter (-> bytes? bytes? bytes? bytes?)]          ; with this filter, for one that has none
  [tail-with-boxes (-> bytes? bytes? bytes? bytes?)]           ; those of the comments
  ;; The merged ranges without those that gone? says, by their corners, and with one more, or #f for none more.
  [tail-with-merges (-> bytes? bytes? (-> merge? any/c) (or/c #f merge?) bytes?)]
  ;; Calls found with the name, the start and the end of each element at this depth, 0 being the outermost, until it gives something else than #f.
  [at-depth (-> bytes? exact-nonnegative-integer? (-> bytes? exact-nonnegative-integer? exact-nonnegative-integer? any/c) any/c)]))
(require (only-in "sheet.rkt" merge))

(define (tag-start bs i) (if (= (bytes-ref bs i) 60) i (tag-start bs (sub1 i))))
(define (at-depth bs depth found)
  (define now 0)
  (define from 0)
  (let/ec return
    (scan-xml bs
              (lambda (_name i _to) (when (= now depth) (set! from (tag-start bs i))) (set! now (add1 now)))
              (lambda (name after)
                (set! now (sub1 now))
                (when (= now depth) (let ([its (found name from after)]) (when its (return its)))))
              #f)
    #f))

(define after-drawing '(#"legacyDrawing" #"legacyDrawingHF" #"drawingHF" #"picture" #"oleObjects" #"controls" #"AlternateContent" #"webPublishItems" #"tableParts" #"extLst"))
(define after-merges
  (append '(#"phoneticPr" #"conditionalFormatting" #"dataValidations" #"hyperlinks" #"printOptions" #"pageMargins" #"pageSetup" #"headerFooter" #"rowBreaks" #"colBreaks" #"customProperties" #"cellWatches"
            #"ignoredErrors" #"smartTags" #"drawing")
          after-drawing))
(define (tail-with tail prefix element followers)
  (define opened (bytes-append #"<" prefix #"w><" prefix #"sheetData>"))      ; the tail begins with the end of the rows
  (define whole (bytes-append opened tail))
  (define at
    (- (or (at-depth whole 1 (lambda (name from _to) (and (member name followers) from)))
           (caar (regexp-match-positions #px#"</[^<>]*>\\s*$" whole)))
       (bytes-length opened)))
  (bytes-append (subbytes tail 0 at) element (subbytes tail at)))

(define (linked prefix name id) (bytes-append #"<" prefix name #" xmlns:r=\"" (string->bytes/utf-8 relationships-type) #"\" r:id=\"" id #"\"/>"))
(define (tail-with-drawing tail prefix id) (tail-with tail prefix (linked prefix #"drawing" id) after-drawing))
(define (tail-with-filter tail prefix element) (tail-with tail prefix element (append '(#"sortState" #"dataConsolidate" #"customSheetViews" #"mergeCells") after-merges)))
(define (tail-with-boxes tail prefix id) (tail-with tail prefix (linked prefix #"legacyDrawing" id) (cdr after-drawing)))

(define list-rx #px#"(?s:<((?:[^:<> /]+:)?mergeCells)(?:\\s[^>]*)?(?:(?<=/)>|>.*?</\\1>))")
(define (tail-with-merges tail prefix gone? more)
  (define (range-of element)
    (define m (regexp-match #px#"\\sref=[\"']([^\"':]+)(?::([^\"']+))?[\"']" element))
    (define a (and m (parse-place (bytes->string/latin-1 (cadr m) #\?))))
    (define z (if (and m (caddr m)) (parse-place (bytes->string/latin-1 (caddr m) #\?)) a))
    (and a z (merge (car a) (cdr a) (car z) (cdr z))))
  (define old (let ([m (regexp-match list-rx tail)]) (if m (regexp-match* #px#"<((?:[^:<> /]+:)?mergeCell)\\s[^>]*(?:(?<=/)>|>\\s*</\\1>)" (car m) #:match-select car) '())))
  (define left (filter (lambda (e) (let ([m (range-of e)]) (not (and m (gone? m))))) old))
  (define (place r c) (string-append (column->letters c) (number->string (add1 r))))
  (define all
    (if more
        (append left (list (bytes-append #"<" prefix #"mergeCell ref=\"" (string->bytes/latin-1 (string-append (place (merge-top more) (merge-left more)) ":" (place (merge-bottom more) (merge-right more)))) #"\"/>")))
        left))
  (define without (regexp-replace list-rx tail #""))
  (if (null? all)
      without
      (tail-with without prefix
                 (bytes-append #"<" prefix #"mergeCells count=\"" (string->bytes/latin-1 (number->string (length all))) #"\">" (apply bytes-append all) #"</" prefix #"mergeCells>")
                 after-merges)))
