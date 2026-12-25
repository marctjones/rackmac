#lang racket/base
;; What the parts of an Excel file list, one more or another: the sheets of the workbook, the relationships of a part, and the types of all. In bytes, so that all else stays.
(require racket/contract/base)
(provide
 relationships-type
 (contract-out
  [sheet-tag byte-pregexp?]                                    ; a sheet's element in the workbook's own part
  [with-tab (-> bytes? exact-nonnegative-integer? (-> bytes? bytes?) bytes?)]
  [with-last-element (-> bytes? bytes? (-> bytes? bytes?) (or/c #f bytes?))]
  [one-more-link (-> (or/c #f bytes?) bytes? string? (values bytes? bytes?))]
  [link-type (-> string? bytes?)]                              ; the whole name of a relationship's type, as Office writes it
  [type-like (-> bytes? string? bytes?)]                       ; the same as these relationships have it, as another edition of the standard has others
  [link-changed (-> bytes? string? string? bytes?)]            ; the relationship of this id leads to another part
  [typed (-> bytes? string? bytes? (or/c #f bytes?))]          ; the types with one more part's, the end of its type's name given
  [typed-like (-> bytes? string? string? (or/c #f bytes?))]))  ; or with the type that another part has

(define utf-8 string->bytes/utf-8)
(define relationships-type "http://schemas.openxmlformats.org/officeDocument/2006/relationships")
(define sheet-tag #px#"(?s:<(?:[^:<> /]+:)?sheet\\s[^>]*?(?:/>|>\\s*</(?:[^:<> /]+:)?sheet>))")
;; The workbook's own part with another element, given the old one, for the so many-th sheet.
(define (with-tab bs n change)
  (define at (list-ref (regexp-match-positions* sheet-tag bs) n))
  (bytes-append (subbytes bs 0 (car at)) (change (subbytes bs (car at) (cdr at))) (subbytes bs (cdr at))))
;; A part with one more element at the end of the list of this name, or #f without such a list. element: given the prefix of the list's name.
(define (with-last-element bs name element)
  (define m (regexp-match-positions (byte-pregexp (bytes-append #"</((?:[^:<> /]+:)?)" name #"\\s*>")) bs))
  (and m (bytes-append (subbytes bs 0 (caar m)) (element (subbytes bs (caadr m) (cdadr m))) (subbytes bs (caar m)))))

(define relations-type #"http://schemas.openxmlformats.org/package/2006/relationships")
;; The bytes of a part's relationships with one more, and its id. type: its whole name. target: from the package's root.
(define (one-more-link bs type target)
  (define now (or bs (bytes-append #"<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>\n<Relationships xmlns=\"" relations-type #"\"></Relationships>")))
  (define open (regexp-replace #px#"<((?:[^:<> /]+:)?Relationships)((?:\\s[^>]*)?)/>\\s*$" now #"<\\1\\2></\\1>"))      ; one that is empty
  (define id (for/first ([n (in-naturals 1)] #:unless (regexp-match? (byte-regexp (bytes-append #"[\"']rId" (utf-8 (number->string n)) #"[\"']")) open)) (utf-8 (format "rId~a" n))))
  (values (or (with-last-element open #"Relationships"
                (lambda (p) (bytes-append #"<" p #"Relationship Id=\"" id #"\" Type=\"" type #"\" Target=\"/" (utf-8 target) #"\"/>")))
              open)
          id))


(define (link-type name) (utf-8 (string-append relationships-type "/" name)))
(define (type-like bs name)
  (define m (regexp-match (byte-pregexp (bytes-append #"Type=[\"']([^\"']*/" (utf-8 name) #")[\"']")) bs))
  (if m (cadr m) (link-type name)))
(define (link-changed bs id target)
  (regexp-replace (byte-pregexp (bytes-append #"<(?:[^:<> /]+:)?Relationship\\s[^>]*?\\bId=[\"']" (utf-8 (regexp-quote id)) #"[\"'][^>]*>")) bs
                  (lambda (all) (regexp-replace #px#"(\\sTarget=)(?:\"[^\"]*\"|'[^']*')" all (lambda (_all before) (bytes-append before #"\"/" (utf-8 target) #"\""))))))
(define (typed bs name type)
  (with-last-element bs #"Types" (lambda (p) (bytes-append #"<" p #"Override PartName=\"/" (utf-8 name) #"\" ContentType=\"application/vnd.openxmlformats-officedocument." type #"\"/>"))))
(define (typed-like bs name to)
  (define m (regexp-match (byte-pregexp (bytes-append #"<(?:[^:<> /]+:)?Override\\s[^>]*?\\bPartName=[\"']/?(?i:" (utf-8 (regexp-quote name)) #")[\"'][^>]*>")) bs))
  (if m      ; a part without one has the type of its ending, as the new one then does
      (with-last-element bs #"Types" (lambda (_p) (regexp-replace #rx#"[^/]>$" (regexp-replace #px#"(\\bPartName=)(?:\"[^\"]*\"|'[^']*')" (car m) (lambda (_all before) (bytes-append before #"\"/" (utf-8 to) #"\"")))
                                                                  (lambda (end) (bytes-append (subbytes end 0 1) #"/>")))))
      bs))
