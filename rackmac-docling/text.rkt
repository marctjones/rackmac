#lang racket/base
;; A Docling document as a text and what is said of its places (docs/DOCLING.md, section 3): each paragraph is a line, each cell of a table too, as in the text
;; of a Word document (rackmac-docx/text.rkt). The names are that module's where they mean the same:
;;   on letters   bold italic underline strike word-position link heading comment; word-font, which is 'code for code in a sentence; word-field, on words
;;                that stay as they are, with the reference of their item; word-object, on the letter that stands for a picture
;;   on breaks    word-paragraph, the paragraph that ends here, if it can be changed: its reference, or for a cell the table's and which of its cells it is;
;;                word-break 'line, on a line in it; ends column-span row-span word-table word-row word-columns of tables; list-level word-outline word-next
;; and its own, on breaks:
;;   docling-item   (list label level), what sort of paragraph it is: Docling's own word for it, and the level of a heading or #f
;;   docling-list   (list group mark), the list that an item is in and what stands before it (list-marks in tree.rkt)
;;   docling-ref    the item, of what is shown and cannot be changed; docling-table, the table that ends here; docling-header, on a heading cell;
;;                  docling-cell, which of the table's cells ends here, also one that cannot be changed
;;   word-one-piece Enter makes a new line in it and no paragraph, for the file has no place for one there
;;   word-plain     its letters cannot be formatted
(require racket/contract/base racket/list racket/string net/base64 "json.rkt" "tree.rkt")
(provide (contract-out
          ;; (cons string settings), each setting a (list from to key value) with from < to
          [document->text (-> jobj? (cons/c string? list?))]
          [plain-paragraph (listof pair?)])       ; what the break of an ordinary paragraph says
         no-line-breaks heading-number outline-pairs)

(define plain-paragraph '((docling-item . ("text" #f))))
(define most-cells 100000)                  ; of one table that is shown; what a file says of its size can be anything
(define most-picture-bytes (* 24 1024 1024))
(define most-depth 100)

;; A document's title is the first level and a section's heading of level 1 the second, as in what Docling makes of it.
(define (heading-number label level)
  (cond [(string=? label "title") 1]
        [(member label '("section_header" "field_heading")) (max 2 (min 6 (add1 (or level 1))))]
        [else #f]))
(define (outline-pairs label level)
  (define n (heading-number label level))
  (if n (list (cons 'word-outline n) (cons 'word-next plain-paragraph)) '()))

;; Letters that a text here cannot have, each as another one: so that a place in what is shown is that place in the file's words.
(define (no-line-breaks s) (regexp-replace* #px"[\u0001-\u0008\u000B-\u001F\uFFFC\uFFFE\uFFFF]|\u0000" s " "))

;; What is said of a place never changes, so its strings do not either.
(define (settled v)
  (cond [(pair? v) (cons (settled (car v)) (settled (cdr v)))]
        [(string? v) (string->immutable-string v)]
        [(bytes? v) (bytes->immutable-bytes v)]
        [else v]))

(define (document->text root)
  (define items (index root))
  (define older? (older-runs? root))
  (define changeable? (changeable-version? root))
  (define out (open-output-string))
  (define at 0)
  (define settings '())
  (define (write! s) (write-string s out) (set! at (+ at (string-length s))))
  (define (say! from to key value) (when (and value (< from to)) (set! settings (cons (list from to (settled key) (settled value)) settings))))
  (define seen (make-hash))
  (define comments (comments-in items))

  ;; ---- a paragraph

  ;; runs: what is in it. id: what names it if it can be changed. on-breaks: (key . value) on each of its breaks. on-last: on the last alone.
  (define (paragraph! runs id on-breaks [on-last '()] #:heading [heading #f])
    (define start at)
    (define (break! last?)
      (define from at)
      (write! "\n")
      (for ([p (in-list on-breaks)]) (say! from at (car p) (cdr p)))
      (cond [last? (when (and id changeable?) (say! from at 'word-paragraph id))
                   (for ([p (in-list on-last)]) (say! from at (car p) (cdr p)))]
            [else (say! from at 'word-break 'line)
                  (when (assq 'ends on-last) (say! from at 'ends 'cell-paragraph))]))
    (for ([r (in-list runs)])
      (for ([line (in-list (string-split (no-line-breaks (run-text r)) "\n" #:trim? #f))] [i (in-naturals)])
        (when (> i 0) (break! #f))
        (define from at)
        (write! line)
        (for ([m (in-list (run-marks r))]) (say! from at (car m) (cdr m)))
        (when (run-fixed? r) (say! from at 'word-field (run-ref r)))
        (say! from at 'heading heading)))
    (define end at)
    (break! #t)
    (cons start end))

  (define (item! ref on-breaks #:one-piece? [one-piece? #f])
    (define item (hash-ref items ref))
    (define label (item-label item))
    (define level (and (member label '("section_header" "field_heading")) (jinteger (jref item "level") 1)))
    (define plain? (and (member label '("code" "formula")) #t))
    (define shown (joined (runs-of items ref) older?))
    ;; a formula that Docling could not read has only what stood on the page
    (define runs (if (and (null? shown) (string=? label "formula")) (list (run (jstring (jref item "orig") "") '() ref #f)) (if plain? (map (lambda (r) (struct-copy run r [marks '()])) shown) shown)))
    (define its-place
      (paragraph! runs ref #:heading (heading-number label level)
                  (append (list (cons 'docling-item (list (string->immutable-string label) level)) (cons 'word-one-piece (or plain? one-piece?)) (cons 'word-plain plain?)) (outline-pairs label level) on-breaks)))
    (define-values (from to) (values (car its-place) (cdr its-place)))
    (for ([c (in-list (append (hash-ref comments ref '()) (let ([group (rich-group items ref)]) (if (and group (not (equal? group ref))) (hash-ref comments group '()) '()))))])
      (define-values (a b) (values (first c) (second c)))
      (say! (if a (min to (+ from a)) from) (if b (min to (+ from b)) to) (cons 'comment (third c)) (fourth c))))

  (define (object! what label detail ref)
    (define from at)
    (write! "\uFFFC")
    (say! from at 'word-object (list what label detail))
    (define end at)
    (write! "\n")
    (say! end at 'docling-ref (string->immutable-string ref)))
  (define (fixed! words ref)      ; what is only shown
    (void (paragraph! (list (run words '() #f #f)) #f (list (cons 'docling-item '("fixed" #f)) (cons 'docling-ref (string->immutable-string ref))))))

  ;; ---- the tree

  ;; level: how many lists it is in. open?: whether a paragraph can stand beside it.
  (define (walk! ref level open? depth)
    (define item (hash-ref items ref #f))
    (unless (or (not item) (hash-ref seen ref #f) (> depth most-depth))
      (hash-set! seen ref #t)
      (define (children! refs [level level] [open? open?]) (for ([r (in-list refs)]) (walk! r level open? (add1 depth))))
      (define children (refs-in item "children"))
      (define kind (second (string-split ref "/")))
      (cond
        [(member (jstring (jref item "content_layer") "body") '("background" "invisible" "notes")) (void)]
        [(list-group? items ref)
         (define marks (list-marks items ref))
         (for ([r (in-list children)])
           (define m (assoc r marks))
           (cond [(and m (not (hash-ref seen r #f))) (list-item! r (add1 level) (list (string->immutable-string ref) (cdr m)) (add1 depth))]
                 [else (walk! r (add1 level) #f (add1 depth))]))]
        [(inline-group? items ref) (for ([r (in-list children)]) (hash-set! seen r #t)) (item! ref '() #:one-piece? (not open?))]
        [(text-item? ref) (text! ref '() children open? (lambda (rest) (children! rest level (and open? (open-place? items ref)))))]
        [(string=? kind "tables") (table! ref children!)]
        [(string=? kind "pictures")
         (define-values (captions notes) (attached items ref))
         (picture! ref item)
         (children! (append captions notes) level #f)]
        [(member kind '("key_value_items" "form_items"))
         (define cells (filter (lambda (c) (not (hash-ref items (ref-of (jref c "item_ref")) #f))) (jarray (jref (jref item "graph") "cells"))))
         (define words (filter (lambda (s) (not (string=? s ""))) (map (lambda (c) (item-text c)) cells)))
         (for ([w (in-list words)]) (fixed! w ref))
         (children! children level #f)]
        [else (children! children level (and (open-place? items ref) (or open? (not (string=? kind "groups")) (equal? ref "#/body"))))])))
  ;; An item with words, or with none and nothing in it: one that is there only for what is in it has no line.
  (define (text! ref on-breaks children open? children!)
    (define group (rich-group items ref))
    (define others (if group (remove group children) children))
    (when group (for-each (lambda (r) (hash-set! seen r #t)) (cons group (refs-in (hash-ref items group) "children"))))
    (define item (hash-ref items ref))
    (when (or group (null? children) (not (string=? (item-text item) "")))
      (item! ref on-breaks #:one-piece? (or (not open?) (equal? (item-label item) "caption"))))
    (children! others))
  (define (list-item! ref level its-list depth)
    (hash-set! seen ref #t)
    (define item (hash-ref items ref))
    (text! ref (list (cons 'docling-list its-list) (cons 'list-level (min 9 level))) (refs-in item "children") #t
           (lambda (rest) (for ([r (in-list rest)]) (walk! r level #f (add1 depth))))))

  (define (picture! ref item)
    (define image (jref item "image"))
    (define bytes (image-bytes image))
    (define dots (let ([n (jinteger (jref image "dpi") 72)]) (if (> n 0) n 72)))
    (define (side key) (let ([n (jinteger (jref (jref image "size") key))]) (and n (> n 0) (/ (* n 96) dots))))
    (define name (if (equal? (item-label item) "chart") "Chart" "Picture"))
    (define about (picture-class item))
    (object! 'image name (and bytes (list "picture" (side "width") (side "height") (or about "") bytes)) ref))

  ;; ---- tables

  (define (table! ref children!)
    (define data (jref (hash-ref items ref) "data"))
    (define-values (rows columns) (values (jinteger (jref data "num_rows") 0) (jinteger (jref data "num_cols") 0)))
    (define-values (captions notes) (attached items ref))
    (children! captions 0 #f)
    (cond
      [(and (> rows 0) (> columns 0) (<= (* rows columns) most-cells))
       (define-values (places covered) (place-cells data rows columns))
       (define name (string->immutable-string ref))
       (for ([r (in-range rows)])
         (for ([c (in-range columns)])
           (define place (+ (* r columns) c))
           (define its (vector-ref places place))
           (cond [its (cell! name (first its) (second its) (third its) (fourth its))]
                 [else (define from at)
                       (write! "\n")
                       (say! from at 'ends 'cell)
                       (unless (vector-ref covered place)       ; the file has no cell here, and gets one when something is typed
                         (when changeable? (say! from at 'word-paragraph (string->immutable-string (format "~a/none/~a/~a" ref r c))))
                         (say! from at 'word-one-piece #t)
                         (say! from at 'word-plain #t))]))
         (define from at)
         (write! "\n")
         (say! from at 'ends 'row)
         (when changeable? (say! from at 'word-row (list name r))))
       (define from at)
       (write! "\n")
       (say! from at 'ends 'table)
       (say! from at 'docling-table name)
       (when changeable? (say! from at 'word-table name) (say! from at 'word-columns (range columns)))]
      [else (object! 'table (if (> (* rows columns) most-cells) "Table, too large to be shown" "Empty table") #f ref)])
    (children! notes 0 #f))
  (define (cell! name i cell row-span column-span)
    (define host (cell-host items cell))
    (define-values (runs id plain?)
      (cond [(eq? host 'many)
             (define words (words-of items (ref-of (jref cell "ref"))))
             (values (list (run (if (string=? words "") (item-text cell) words) '() #f #f)) #f #t)]
            [host (values (joined (runs-of items host) older?) #t #f)]
            [else (values (list (run (item-text cell) '() #f #f)) #t #t)]))
    (define header? (or (eq? (jref cell "column_header") #t) (eq? (jref cell "row_header") #t)))
    (void (paragraph! runs (and id (string->immutable-string (format "~a/cells/~a" name i)))
                      (list (cons 'word-one-piece #t) (cons 'word-plain plain?) (cons 'docling-header header?))
                      (list (cons 'ends 'cell) (cons 'docling-cell i) (cons 'column-span (and (> column-span 1) column-span)) (cons 'row-span (and (> row-span 1) row-span))))))

  (walk! "#/body" 0 #t 0)
  (when (= at 0) (void (paragraph! '() "#/body/empty" plain-paragraph)))
  (cons (string->immutable-string (get-output-string out)) (sort settings < #:key car)))

;; Where each cell begins: a vector with (list which cell row-span column-span) or #f, by rows; and which places are under another one's.
(provide place-cells)
(define (place-cells data rows columns)
  (define places (make-vector (* rows columns) #f))
  (define covered (make-vector (* rows columns) #f))
  (for ([(cell i) (in-indexed (jarray (jref data "table_cells")))])
    (define (its key default) (jinteger (jref cell key) default))
    (define-values (r c) (values (its "start_row_offset_idx" -1) (its "start_col_offset_idx" -1)))
    (when (and (< -1 r rows) (< -1 c columns))
      (define r-end (max (add1 r) (min rows (its "end_row_offset_idx" (+ r (its "row_span" 1))))))
      (define c-end (max (add1 c) (min columns (its "end_col_offset_idx" (+ c (its "col_span" 1))))))
      (define its-places (for*/list ([y (in-range r r-end)] [x (in-range c c-end)]) (+ (* y columns) x)))
      ;; of two cells in one place the first is shown
      (unless (ormap (lambda (p) (vector-ref covered p)) its-places)
        (for ([p (in-list its-places)]) (vector-set! covered p #t))
        (vector-set! places (first its-places) (list i cell (- r-end r) (- c-end c))))))
  (values places covered))

;; ---- pictures and comments -----------------------------------------------------------------------------

;; Of a picture that is in the file. One that is somewhere else, in a file or on the web, is only named: a document cannot have another file read.
(define (image-bytes image)
  (define uri (jref image "uri"))
  (define raw (cond [(jstr? uri) (jstr-raw uri)] [(string? uri) (string->bytes/utf-8 uri)] [else #""]))
  (define m (and (< (bytes-length raw) most-picture-bytes) (regexp-match-positions #rx#"^data:image/[a-z+.-]*;base64," raw)))
  (define decoded (if m (base64-decode (regexp-replace* #rx#"\\\\/" (subbytes raw (cdar m)) #"/")) #""))
  (and (> (bytes-length decoded) 0) (bytes->immutable-bytes decoded)))

;; What Docling thinks that a picture shows, such as "bar chart".
(define (picture-class item)
  (define said (jarray (jref (jref (jref item "meta") "classification") "predictions")))
  (define old (append-map (lambda (a) (jarray (jref a "predicted_classes"))) (jarray (jref item "annotations"))))
  (define name (for/or ([p (in-list (append said old))]) (jstring (jref p "class_name"))))
  (and name (string->immutable-string (string-replace name "_" " "))))

;; reference -> (list from to id detail) each. from and to: in the item's words, or #f for all of them. detail: as of a comment in a Word document,
;; (list who when words what-it-answers done?).
(define (comments-in items)
  (for*/fold ([found (hash)]) ([(ref item) (in-hash items)] #:when (jobj? item) [c (in-list (jarray (jref item "comments")))])
    (define id (ref-of c))
    (define said (words-of items (or id "")))
    (define m (regexp-match #px"^\\[author: ([^\\]]*?)(?:, time: ([^\\]]*))?\\]:? ?(.*)$" (string-replace said "\n" " ")))
    (define range (jarray (jref c "range")))
    (define (frozen s) (and s (string->immutable-string s)))
    (cond [(string=? said "") found]
          [else (define detail (if m (list (frozen (second m)) (frozen (third m)) (frozen (fourth m)) #f #f) (list #f #f (frozen said) #f #f)))
                (define its (list (and (= (length range) 2) (jinteger (first range))) (and (= (length range) 2) (jinteger (second range))) (frozen id) detail))
                (hash-update found ref (lambda (l) (append l (list its))) '())])))
