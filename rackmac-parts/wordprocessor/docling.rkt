#lang rackmac/part
;; Docling documents (docs/DOCLING.md): what Docling makes of a PDF or another file, as JSON. One opens as a formatted text with what is said of its places in
;; the names of a .docx document's, so typing, the letters' looks, links, tables and pictures are what they are there. Its own are what a paragraph is, which
;; Docling says in a word of its own, its lists, and how it looks.
(require racket/list racket/string rackmac/docling rackmac/documents rackmac/editor rackmac/shell rackmac/text
         "comment-data.rkt" "format.rkt" "link-commands.rkt" "look.rkt" "table-commands.rkt" "typing.rkt")
(provide add-docling!)

(define (add-docling!)
  (register! 'kind-words 'docling (kind-words "Docling" #f #f 0))
  (register! 'document-kind 'docling
             (make-text-kind 'docling #:empty (lambda () (decode (new-docling))) #:doc "A Docling document: what Docling read from a file, with its headings, lists, tables and pictures."
                             #:decode decode #:encode (lambda (document _file) (encode document))))
  ;; its files are .json as many others are
  (register! 'kind-by-words 'docling (list "*.json" docling-mark))
  (register! 'text-source 'docling 'code)
  (define here (in-kind 'docling))
  (register! 'change-filter 'docling-typing typed-here #:scope here #:doc "Gives new text the look of what is round it, and leaves what could not be saved as it is.")
  (add-letter-commands! here)
  (add-link-commands! here #:look '())
  (add-table-commands! here #:new? #f)
  (add-paragraph-commands! here)
  (define (its what record) (hash-ref (document-record-derived record) what #f))
  (define (computed! what compute help) (register! 'derived what (derived compute 40) #:scope here #:doc help))
  (computed! 'docling-look look "How a Docling document looks.")
  (computed! 'docling-labels labels "The numbers, bullets and boxes of a Docling document.")
  (computed! 'wordprocessor-pictures wordprocessor-pictures "The pictures of a Docling document.")
  (register! 'text-decorations 'docling (lambda (record) (filter values (for/list ([what (in-list '(docling-look docling-labels wordprocessor-pictures))]) (its what record)))) #:scope here)
  (computed! 'wordprocessor-headings headings "The headings of a Docling document.")
  (register! 'text-outline 'docling (lambda (record) (map (lambda (h) (apply outline-entry h)) (or (its 'wordprocessor-headings record) '()))) #:scope here)
  (computed! 'wordprocessor-notes comments "The comments in a Docling document.")
  (register! 'text-notes 'docling (lambda (record) (map (lambda (n) (apply margin-note n)) (or (its 'wordprocessor-notes record) '()))) #:scope here)
  (register! 'text-links 'docling link-in #:scope here))

;; The file goes with the text, in 'word-file on all of it, as that of a .docx document does (file.rkt).
(define (decode bytes)
  (define file (bytes->immutable-bytes bytes))
  (define read (read-docling file))
  (if (string? read) read (make-document (string->rope (car read)) (cons (list 0 (string-length (car read)) 'word-file file) (cdr read)))))
(define (encode document)
  (define settings (property-set->list (document-properties document)))
  (write-docling (for/first ([s (in-list settings)] #:when (eq? (third s) 'word-file)) (fourth s)) (rope->string (document-text document)) settings))

(define (said-at document at) (property-set-at (document-properties document) at))
(define (text-start document end) (let ([text (document-text document)]) (rope-line->offset text (rope-offset->line text (first (breaks-of document end))))))

;; Below the last paragraph is a place to type, and what is typed there is a new one. It goes on with a list, and is ordinary text below all else, such as a picture
;; or the footer of a page.
(define (typed-here e document)
  (define change (edit-change e))
  (define n (rope-length (document-text document)))
  (define asked (if (document-change? change) (document-change-edits change) '()))
  (define one (and (pair? asked) (null? (rest asked)) (first asked)))
  (define last-one (and (> n 0) (said-at document (sub1 n))))
  (cond
    [(and one (= (first one) (second one) n) (not (string=? (third one) "")) (hash-ref last-one 'word-paragraph (hash-ref last-one 'docling-ref #f))
          (not (and (hash-ref last-one 'word-paragraph #f) (member (first (hash-ref last-one 'docling-item '(#f))) '("text" "list_item"))))
          (hash-ref last-one 'word-file #f)
          (writable? document)
          (not (memq (hash-ref (edit-note e) 'purpose 'edit) '(undo redo background))))
     (define words (string-append (string-trim (regexp-replace* #px"[\u0001-\u0008\u000B-\u001F\uFFFC\r]+" (third one) " ") "\n" #:left? #f) "\n"))
     (define to (+ n (string-length words)))
     (define breaks (for/list ([c (in-string words)] [i (in-naturals n)] #:when (char=? c #\newline)) i))
     (text-change document (list (list n n words))
                  #:set (cons (list n to 'word-file (hash-ref last-one 'word-file))
                              (for*/list ([at (in-list breaks)] [p (in-list (cons '(word-paragraph . new) plain-paragraph))]) (list at (add1 at) (car p) (cdr p)))))]
    [else (typed e document)]))
;; One of a later version of Docling has no paragraph that can be changed.
(define (writable? document) (for/or ([p (in-list (property-set->list (document-properties document)))]) (eq? (third p) 'word-paragraph)))

;; ---- what a paragraph is --------------------------------------------------------------------------------

(define (add-paragraph-commands! here)
  (define (add! name title help run keys group order) (add-command! here name title help run keys group order))
  (define (kind name title words label level order keys) (add! name title (string-append "Makes the selected paragraphs " words ".") (make-them words (lambda (_document _end) (as label level))) keys 30 order))
  (kind 'docling-text "&Normal Text" "ordinary text" "text" #f 10 "Mod+Alt+0")
  (kind 'docling-title "&Title" "the title" "title" #f 20 #f)
  (kind 'docling-heading-1 "Heading &1" "headings of the first level" "section_header" 1 30 "Mod+Alt+1")
  (kind 'docling-heading-2 "Heading &2" "headings of the second level" "section_header" 2 40 "Mod+Alt+2")
  (kind 'docling-heading-3 "Heading &3" "headings of the third level" "section_header" 3 50 "Mod+Alt+3")
  (add! 'docling-bullets "Bulleted &List" "Makes the selected paragraphs a list with bullets, or ordinary ones again." (toggle-list 'bullet '(bullet "-" "" "" #t)) "Mod+Shift+8" 40 10)
  (add! 'docling-numbering "Num&bered List" "Numbers the selected paragraphs, or no longer." (toggle-list 'number '(number 1 "" "." #t)) "Mod+Shift+7" 40 20)
  (register! 'toolbar-item 'docling-bullets (toolbar-item 'docling-bullets 'text-bullet-list 30 30) #:scope here))

(define paragraph-keys '(docling-item docling-list list-level word-outline word-next))
(define (as label level) (cons (cons 'docling-item (list label level)) (outline-pairs label level)))
(define (as-item name mark level) (list* (cons 'docling-list (list name mark)) (cons 'list-level level) (as "list_item" #f)))

;; Those of the selection that can be something else: not a cell, nor a caption, a formula or a program, which the file has in a place of their own.
(define (chosen ctx)
  (define document (context-value ctx))
  (define ends (filter (lambda (end) (not (hash-ref (said-at document end) 'word-one-piece #f))) (ends-in document (context-selection ctx))))
  (when (null? ends) (error "That part of the document cannot be changed here."))
  ends)
;; says: a document and where a paragraph ends -> what its breaks say from now on, of paragraph-keys, as pairs.
(define ((make-them label says) ctx) (change-them! ctx label (chosen ctx) says))
(define (change-them! ctx label ends says)
  (define document (context-value ctx))
  (define-values (sets removals)
    (for*/fold ([sets '()] [removals '()]) ([end (in-list ends)] [wanted (in-value (says document end))])
      (define from (text-start document end))
      (define level (let ([p (assq 'word-outline wanted)]) (and p (cdr p))))
      (define-values (s r)
        (for*/fold ([sets sets] [removals removals]) ([at (in-list (breaks-of document end))] [key (in-list paragraph-keys)])
          (define now (hash-ref (said-at document at) key #f))
          (define p (assq key wanted))
          (cond [(equal? now (and p (cdr p))) (values sets removals)]
                [p (values (cons (list at (add1 at) key (cdr p)) sets) removals)]
                [else (values sets (cons (list at (add1 at) key) removals))])))
      (cond [(= from end) (values s r)]
            [level (values (cons (list from end 'heading level) s) r)]
            [else (values s (cons (list from end 'heading) r))])))
  (commit! ctx (string-titlecase label) sets removals))

(define ((toggle-list kind mark) ctx)
  (define document (context-value ctx))
  (define ends (chosen ctx))
  (define (list-at end) (hash-ref (said-at document end) 'docling-list #f))
  (define (of-kind? l) (and l (eq? (first (second l)) kind)))
  (define label (if (eq? kind 'bullet) "Bulleted List" "Numbered List"))
  (cond
    [(andmap (lambda (end) (of-kind? (list-at end))) ends) (change-them! ctx label ends (lambda (_document _end) (as "text" #f)))]
    [else
     ;; one below an item of such a list goes on with that list
     (define start (text-start document (first ends)))
     (define above (and (> start 0) (list-at (sub1 start))))
     (define new (if (of-kind? above) above (list (new-name document) mark)))
     (change-them! ctx label ends
       (lambda (_document end)
         (define now (list-at end))
         (if now
             (as-item (first now) (if (of-kind? now) (second now) mark) (hash-ref (said-at document end) 'list-level 1))
             (as-item (first new) (second new) (if (of-kind? above) (hash-ref (said-at document (sub1 start)) 'list-level 1) 1)))))]))
(define (new-name document)
  (define taken
    (for/fold ([n 0]) ([p (in-list (property-set->list (document-properties document)))] #:when (eq? (third p) 'docling-list))
      (define m (regexp-match #rx"^list-([0-9]+)$" (first (fourth p))))
      (if m (max n (string->number (second m))) n)))
  (string->immutable-string (format "list-~a" (add1 taken))))

;; ---- how it looks ----------------------------------------------------------------------------------------

(define quiet (text-style #:slant 'italic #:color 'text-2))
(define code (text-style #:family 'code))
(define strong (text-style #:weight 'bold))
(define looks      ; Docling's word for a paragraph -> how all of it looks
  (hash "caption" quiet "footnote" (text-style #:size 0.9) "page_header" quiet "page_footer" quiet "field_hint" quiet "fixed" quiet "code" code "formula" code
        "field_key" strong "marker" strong))

(define (look document)
  (define text (document-text document))
  (define (breaks from to) (filter (lambda (at) (char=? #\newline (string-ref (rope-ref-string text at (add1 at)) 0))) (range from to)))
  (define (line from to s) (append* (for/list ([at (in-list (breaks from to))]) (let ([start (rope-line->offset text (rope-offset->line text at))]) (if (< start at) (list (style-range start at s)) '())))))
  (decoration-set
   (append*
    (for/list ([p (in-list (property-set->list (document-properties document)))])
      (define-values (from to key value) (apply values p))
      (case key
        [(docling-item) (let ([s (hash-ref looks (first value) #f)]) (if s (line from to s) '()))]
        [(docling-header) (line from to strong)]
        [(word-font) (list (style-range from to code))]
        [(word-position) (list (style-range from to (text-style #:size small) #:priority 1))]
        [(word-object) (if (shows-picture? value) '() (list (replace-range from to (picture-words value (third value)) #:style 'dim)))]
        [else (if (pair? key) (list (style-range from to commented #:priority 2)) '())])))))

(define boxes (hash "checkbox_selected" "\u2611" "checkbox_unselected" "\u2610"))
;; What stands before a paragraph. The items of a list that counts are counted anew after each change, as they are when it is saved.
(define (labels document)
  (define settings (sort (property-set->list (document-properties document)) < #:key first))
  (define (label at text) (line-decoration (text-start document at) #:prefix (string-append text " ")))
  (define ends      ; the breaks that end a paragraph and say one of these
    (for*/list ([p (in-list settings)] #:when (memq (third p) '(docling-item docling-list)) [at (in-range (first p) (second p))]
                #:unless (eq? (hash-ref (said-at document at) 'word-break #f) 'line))
      (list at (third p) (fourth p))))
  (define-values (made _counts)
    (for/fold ([made '()] [counts (hash)]) ([e (in-list ends)])
      (define-values (at key value) (apply values e))
      (cond
        [(eq? key 'docling-item) (let ([box (hash-ref boxes (first value) #f)]) (values (if box (cons (label at box) made) made) counts))]
        [else
         (define-values (name mark) (values (first value) (second value)))
         (define count (hash-ref counts name 0))
         (case (first mark)
           [(number) (values (cons (label at (string-append (third mark) (number->string (+ (second mark) count)) (fourth mark))) made) (hash-set counts name (add1 count)))]
           [(literal) (values (cons (label at (second mark)) made) counts)]
           [else (values (cons (label at (if (member (second mark) '("" "-" "*" "+")) "\u2022" (second mark))) made) counts)])])))
  (decoration-set made))

;; ---- beside it --------------------------------------------------------------------------------------------

(define (comments document)
  (for/list ([c (in-list (sort (comments-of document) < #:key comment-from))]) (list (title-of c) (comment-words c) (comment-from c) (comment-id c))))
(define (link-in record place)
  (define document (document-record-value record))
  (define p (link-of document place))
  (and p (document-link (first p) (second p) (fourth p) (rope-ref-string (document-text document) (first p) (second p)))))
