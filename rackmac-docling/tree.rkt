#lang racket/base
;; A Docling document as what its references say it is: a tree of items (docs/DOCLING.md, section 2). For reading (text.rkt) and writing (write.rkt).
;; An item is named by its reference, such as "#/texts/4", which is its place in one of the document's lists.
(require racket/list racket/string "json.rkt")
(provide (struct-out run)
         kept-lists index ref-of refs-in item-label item-text text-item? inline-group? list-group? open-place?
         older-runs? changeable-version? joined runs-of rich-group words-of marks-of list-marks attached cell-host)

(define kept-lists '("groups" "texts" "pictures" "tables" "key_value_items" "form_items" "field_regions" "field_items" "tracks"))

;; reference -> item, of all that there are.
(define (index root)
  (define items (make-hash))
  (for ([key (in-list '("body" "furniture"))]) (when (jobj? (jref root key)) (hash-set! items (string-append "#/" key) (jref root key))))
  (for* ([key (in-list kept-lists)] [(item i) (in-indexed (jarray (jref root key)))] #:when (jobj? item))
    (hash-set! items (format "#/~a/~a" key i) item))
  items)

(define (ref-of v) (jstring (jref v "$ref" (jref v "cref"))))
(define (refs-in item key) (filter values (map ref-of (jarray (jref item key)))))
(define (item-label item) (jstring (jref item "label") ""))
(define (item-text item) (jstring (jref item "text") ""))
(define (text-item? ref) (string-prefix? ref "#/texts/"))
(define (group? ref) (string-prefix? ref "#/groups/"))
(define (inline-group? items ref) (and (group? ref) (equal? (item-label (hash-ref items ref #f)) "inline")))
(define (list-group? items ref) (and (group? ref) (member (item-label (hash-ref items ref #f)) '("list" "ordered_list")) #t))
;; Whether a paragraph can be put among the children of this one.
(define (open-place? items ref)
  (or (equal? ref "#/body") (string-prefix? ref "#/field_regions/")
      (and (group? ref) (not (list-group? items ref)) (not (inline-group? items ref)))
      (and (text-item? ref) (member (item-label (hash-ref items ref #f)) '("title" "section_header" "field_heading")) #t)))

;; ---- versions ----------------------------------------------------------------------------------------

(define (version root)
  (define m (regexp-match #px"^(\\d+)\\.(\\d+)\\." (jstring (jref root "version") "")))
  (and m (map string->number (cdr m))))
;; Docling refuses a file that is of a later version than its own, so what such a one says is not known here: it is shown and not changed.
(define newest 13)
(define (changeable-version? root) (let ([v (version root)]) (and v (= (first v) 1) (<= (second v) newest))))
;; Before 1.11 a space stands between the runs of a paragraph that is not in the file.
(define (older-runs? root) (let ([v (version root)]) (and v (= (first v) 1) (< (second v) 11))))

;; ---- the words of a paragraph --------------------------------------------------------------------------

;; marks: (key . value), what its formatting is as a property of the text (text.rkt). ref: its item, #f for a space that is not in the file. fixed?: it is shown
;; and stays as it is, such as a formula in a sentence.
(struct run (text marks ref fixed?) #:transparent)

(define (marks-of item)
  (define formatting (jref item "formatting"))
  (define (on? key) (eq? (jref formatting key) #t))
  (define link (jstring (jref item "hyperlink")))
  (define script (jstring (jref formatting "script")))
  (filter cdr (list (cons 'bold (on? "bold")) (cons 'italic (on? "italic")) (cons 'underline (on? "underline")) (cons 'strike (on? "strikethrough"))
                    (cons 'word-position (cond [(equal? script "super") 'super] [(equal? script "sub") 'sub] [else #f]))
                    (cons 'link (and link (string->immutable-string link)))
                    (cons 'word-font (and (equal? (item-label item) "code") 'code)))))

;; The group that has the runs of an item with several, or #f.
(define (rich-group items ref)
  (define item (hash-ref items ref #f))
  (cond [(inline-group? items ref) ref]
        [(and (text-item? ref) (string=? (item-text item) ""))
         (define children (refs-in item "children"))
         (and (pair? children) (inline-group? items (first children)) (first children))]
        [else #f]))
(define (runs-of items ref)
  (let loop ([ref ref] [above '()])
    (define item (hash-ref items ref #f))
    (define group (rich-group items ref))
    (cond
      [(or (not item) (member ref above)) '()]
      [group (append-map (lambda (child) (in-group items child (lambda (r) (loop r (list* ref group above))))) (refs-in (hash-ref items group) "children"))]
      [else (list (run (item-text item) (marks-of item) ref #f))])))
(define (in-group items ref inside)
  (define item (hash-ref items ref #f))
  (cond [(not item) '()]
        [(or (rich-group items ref) (and (text-item? ref) (null? (refs-in item "children")) (member (item-label item) '("text" "paragraph" "code" "reference")))) (inside ref)]
        [else (define words (words-of items ref)) (list (run (if (string=? words "") "\uFFFC" words) '() ref #t))]))

;; As they are shown: with the spaces that an older file leaves out.
(define (joined runs older?)
  (define shown (filter (lambda (r) (not (string=? (run-text r) ""))) runs))
  (if (and older? (pair? shown))
      (cons (first shown)
            (append* (for/list ([r (in-list (rest shown))] [before (in-list shown)])
                       (list (run " " (filter (lambda (m) (member m (run-marks before))) (run-marks r)) #f #f) r))))
      shown))

;; All the words in an item and what is in it, one line for each paragraph.
(define (words-of items ref)
  (define seen (make-hash))
  (define (words ref)
    (define item (hash-ref items ref #f))
    (cond [(or (not item) (hash-ref seen ref #f)) '()]
          [else (hash-set! seen ref #t)
                (define its (let ([t (item-text item)]) (if (and (string=? t "") (equal? (item-label item) "formula")) (jstring (jref item "orig") "") t)))
                (define more (append-map words (refs-in item "children")))
                (define box (assoc (item-label item) '(("checkbox_selected" . "\u2611 ") ("checkbox_unselected" . "\u2610 "))))
                (define all (if (string=? its "") more (cons (string-append (if box (cdr box) "") its) more)))
                (if (inline-group? items ref) (list (string-join all " ")) all)]))
  (string-join (words ref) "\n"))

;; ---- lists ---------------------------------------------------------------------------------------------

;; What stands before each item, (list kind start before after said?): kind is 'bullet or 'literal, with `start` the marker, or 'number, of a list that counts from `start` with these words round
;; each number. said?: whether the file says the numbers, or leaves them to who shows it.
(define (list-marks items group)
  (define its (filter (lambda (r) (equal? (item-label (hash-ref items r #f)) "list_item")) (refs-in (hash-ref items group) "children")))
  (define (marker r) (jstring (jref (hash-ref items r) "marker") "-"))
  (define (numbered? r) (or (eq? (jref (hash-ref items r) "enumerated") #t) (equal? (item-label (hash-ref items group)) "ordered_list")))
  (define-values (numbered others) (partition numbered? its))
  (define parts (map (lambda (r) (regexp-match #px"^(\\D{0,3})(\\d{1,6})(\\D{0,3})$" (marker r))) numbered))
  (define (number i) (string->number (third (list-ref parts i))))
  (define count
    (cond [(null? numbered) #f]
          [(andmap (lambda (r) (member (marker r) '("" "-"))) numbered) (list 'number 1 "" "." #f)]
          [(and (andmap values parts)
                (for/and ([p (in-list parts)] [i (in-naturals (number 0))])
                  (and (string=? (third p) (number->string i)) (equal? (list (second p) (fourth p)) (list (second (first parts)) (fourth (first parts)))))))
           (list 'number (number 0) (string->immutable-string (second (first parts))) (string->immutable-string (fourth (first parts))) #t)]
          [else #f]))
  (define (as-it-is kind r) (list kind (string->immutable-string (marker r)) "" "" #t))
  (append (for/list ([r (in-list numbered)]) (cons r (or count (as-it-is 'literal r))))
          (for/list ([r (in-list others)]) (cons r (as-it-is (if (regexp-match? #px"\\p{L}|\\p{N}" (marker r)) 'literal 'bullet) r)))))

;; ---- what belongs to a table or a picture ----------------------------------------------------------------

;; Its children that are captions of it and notes at it, each a list.
(define (attached items ref)
  (define item (hash-ref items ref))
  (define children (refs-in item "children"))
  (define (own key) (filter (lambda (r) (member r children)) (refs-in item key)))
  (values (own "captions") (remove-duplicates (append (own "footnotes") (own "references")))))

;; Where the words of a cell are when it has an item for them: the reference of a single paragraph, 'many for more than that, or #f when they are in the cell.
(define (cell-host items cell)
  (define ref (ref-of (jref cell "ref")))
  (define item (and ref (hash-ref items ref #f)))
  (cond [(not item) (and ref 'many)]
        [(rich-group items ref) (if (null? (rest* (refs-in item "children"))) ref (if (inline-group? items ref) ref 'many))]
        [(and (text-item? ref) (null? (refs-in item "children"))) ref]
        [(and (group? ref) (not (list-group? items ref)))
         (define children (refs-in item "children"))
         (if (and (= (length children) 1) (text-item? (first children)) (cell-host items (jobj (list (cons "ref" (jobj (list (cons "$ref" (first children)))))))))
             (first children)
             'many)]
        [else 'many]))
(define (rest* l) (if (null? l) '() (rest l)))
