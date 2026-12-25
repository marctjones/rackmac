#lang racket/base
;; A .docx document that as-word.rkt made of an OpenDocument text, back into that file after it was changed (docs/OPEN-DOCUMENT.md, section 5).
;;
;; The file is read again as as-word.rkt read it, and what it gives is compared with the document, paragraph by paragraph and table by table. What is the same stays the
;; very element that it was. A paragraph that differs is written anew from the document: its words with the styles that they had, over which a new style says only what
;; is different now, and in them the file's own elements for all that is no word, such as pictures, fields and marks. So nothing is lost that is not known here.
;; What an OpenDocument text cannot keep, or what is not written yet, is refused in a sentence. Last the new file is read, and it must have the words of the document.
(require file/sha1 racket/contract/base racket/list racket/string
         (only-in "../rackmac-docx/model.rkt" open-docx) (only-in "../rackmac-docx/sections.rkt" docx-pages page-width page-height page-top page-bottom page-left page-right) (only-in "../rackmac-docx/objects.rkt" picture-in) "../rackmac-docx/office-file.rkt" (only-in "../rackmac-docx/package.rkt" read-package package-ref package-set package-xdoc part-rels rels-name rel-id rel-type rel-target)
         (only-in "../rackmac-docx/text.rkt" docx->text word-text-string word-text-settings) "../rackmac-docx/xml.rkt" "as-word.rkt" "package.rkt" "styles.rkt")
(provide (contract-out
          ;; The .odt with what was changed: its own bytes when nothing was. exn:fail:user says why it cannot be written.
          [word->odt (-> bytes? bytes?)]))

(define (cannot why) (raise-user-error (string-append "This change cannot be saved in an OpenDocument text: " why ".")))

(define (word->odt bytes)
  (define word (read-package bytes))
  (define original (or (package-ref word original-name) (raise-user-error "This document was not read from an OpenDocument text.")))
  (define base (package-of original))
  (cond [(equal? word base) original]
        [else (define new (written original base word))
              (unless (eq? new original) (check-same word new))
              new]))

;; A document is written again after each pause in typing, for the copy that a crash leaves, and its original stays the same. So the last one is kept as it was read.
(define last-read (cons #f #f))         ; (cons original package)
(define (package-of original)
  (define kept last-read)
  (cond [(equal? (car kept) original) (cdr kept)]
        [else (define made (odt->package original))
              (set! last-read (cons original made))
              made]))

;; ---- the two documents -------------------------------------------------------------------------------

;; document and the others: outermost elements, or #f. links: id -> where it goes.
;; part: id -> the bytes of the part that it goes to, or #f.
(struct side (document styles numbering comments extended footnotes endnotes settings links part))
(define (side-of p)
  (define rels (part-rels p "word/document.xml"))
  (define (root type)
    (define r (findf (lambda (r) (string-suffix? (or (rel-type r) "") (string-append "/" type))) rels))
    (define xd (and r (package-xdoc p (resolve-target "word/document.xml" (rel-target r)))))
    (and xd (xdoc-root xd)))
  (side (xdoc-root (package-xdoc p "word/document.xml")) (root "styles") (root "numbering") (root "comments") (root "commentsExtended") (root "footnotes") (root "endnotes") (root "settings")
        (for/hash ([r (in-list rels)]) (values (rel-id r) (rel-target r)))
        (part-by-id p "word/document.xml")))
(define ((part-by-id p path) id)
  (define r (findf (lambda (r) (equal? (rel-id r) id)) (part-rels p path)))
  (define its (and r (package-ref p (resolve-target path (rel-target r)))))
  (and (bytes? its) its))

;; A header or footer as if it were the text of a document: path is its part's name, or #f for one that there is not.
(define (story-side p path)
  (define all (side-of p))
  (define xd (and path (package-xdoc p path)))
  (side (x 'w:document '() (list (x 'w:body '() (if xd (x-kids (xdoc-root xd)) '())))) (side-styles all) (side-numbering all) #f #f #f #f #f
        (if path (for/hash ([r (in-list (part-rels p path))]) (values (rel-id r) (rel-target r))) (hash))
        (if path (part-by-id p path) (lambda (_id) #f))))
(define (section-of s) (or (for/last ([e (in-list (x-elements (kid (side-document s) 'w:body)))] #:when (named? e 'w:sectPr)) e) (x 'w:sectPr '() '())))
;; The kinds of pages that have headers and footers of their own.
(define (page-types s)
  (define (on? e) (and e (not (member (x-attr e 'w:val) '("0" "false" "off")))))
  (append '(default) (if (on? (kid (section-of s) 'w:titlePg)) '(first) '()) (if (on? (kid (side-settings s) 'w:evenAndOddHeaders)) '(even) '())))
;; (cons kind type) -> the part's name, of the headers and footers that show.
(define (stories-in p)
  (define s (side-of p))
  (define section (section-of s))
  (define types (map symbol->string (page-types s)))
  (for*/hash ([e (in-list (x-elements section))] #:when (and (named? e 'w:headerReference 'w:footerReference) (member (x-attr e 'w:type "default") types))
              [target (in-value (hash-ref (side-links s) (x-attr e 'r:id) #f))] #:when target)
    (values (cons (if (eq? (x-name e) 'w:headerReference) 'header 'footer) (string->symbol (x-attr e 'w:type "default"))) (resolve-target "word/document.xml" target))))

(define (kid e name) (and e (x-kid e name)))
(define (val e name) (let ([k (kid e name)]) (and k (x-attr k 'w:val))))
(define (int s) (and s (string->number s 10)))
(define (named? e . names) (and (x? e) (memq (x-name e) names) #t))
(define (without attributes . names) (filter (lambda (a) (not (memq (car a) names))) attributes))
(define (with-attribute attributes name value)
  (cond [(not value) (without attributes name)]
        [(assq name attributes) (map (lambda (a) (if (eq? (car a) name) (cons name value) a)) attributes)]
        [else (append attributes (list (cons name value)))]))
(define (digits n) (number->string n))
(define (as-points n) (string-append (if (= n (round n)) (digits (inexact->exact (round n))) (real->decimal-string n 2)) "pt"))
(define (from-twips s) (as-points (/ (or (int s) 0) 20)))

;; The paragraphs that deleted breaks make one of go together: (listof x), of one w:p or more; and all other elements by themselves.
(define (grouped kids)
  (define (goes-on? p) (and (kid (kid (kid p 'w:pPr) 'w:rPr) 'w:del) #t))
  (let loop ([kids (filter x? kids)])
    (cond [(null? kids) '()]
          [(named? (first kids) 'w:p)
           (define-values (before after) (splitf-at kids (lambda (p) (and (named? p 'w:p) (goes-on? p)))))
           (if (and (pair? after) (named? (first after) 'w:p))
               (cons (append before (list (first after))) (loop (rest after)))
               (cons before (loop after)))]
          [else (cons (first kids) (loop (rest kids)))])))

;; ---- letters ----------------------------------------------------------------------------------------

;; What a w:rPr says, with one name for each thing: its value, or #f where it is not so.
(define (letters-of elements)
  (define (its name) (findf (lambda (e) (named? e name)) elements))
  (define (switch . names)
    (define es (filter values (map its names)))
    (and (pair? es) (if (ormap (lambda (e) (not (member (x-attr e 'w:val) '("0" "false" "off")))) es) 'on 'off)))
  (define fonts (its 'w:rFonts))
  (define-values (shade mark) (values (its 'w:shd) (its 'w:highlight)))
  (for*/hasheq ([p (in-list (list (cons 'font (and fonts (or (x-attr fonts 'w:ascii) (x-attr fonts 'w:hAnsi))))
                                  (cons 'bold (switch 'w:b)) (cons 'italic (switch 'w:i)) (cons 'caps (switch 'w:caps)) (cons 'small-caps (switch 'w:smallCaps))
                                  (cons 'strike (switch 'w:strike 'w:dstrike)) (cons 'hidden (switch 'w:vanish))
                                  (cons 'color (let ([c (its 'w:color)]) (and c (string-upcase (x-attr c 'w:val "auto")))))
                                  (cons 'size (let ([s (its 'w:sz)]) (and s (int (x-attr s 'w:val)))))
                                  (cons 'underline (let ([u (its 'w:u)]) (and u (if (equal? (x-attr u 'w:val) "none") 'off 'on))))
                                  (cons 'fill (cond [(and mark (not (equal? (x-attr mark 'w:val) "none"))) (string-upcase (substring (hash-ref highlights (x-attr mark 'w:val) "#ffff00") 1))]
                                                    [shade (string-upcase (or (x-attr shade 'w:fill) "auto"))]
                                                    [mark "AUTO"]
                                                    [else #f]))
                                  (cons 'position (let ([v (its 'w:vertAlign)]) (and v (x-attr v 'w:val))))))]
                #:when (cdr p))
    (values (car p) (cdr p))))
(define highlights
  (hash "yellow" "#ffff00" "green" "#00ff00" "cyan" "#00ffff" "magenta" "#ff00ff" "blue" "#0000ff" "red" "#ff0000" "darkBlue" "#000080" "darkCyan" "#008080" "darkGreen" "#008000"
        "darkMagenta" "#800080" "darkRed" "#800000" "darkYellow" "#808000" "darkGray" "#808080" "lightGray" "#c0c0c0" "black" "#000000" "white" "#ffffff"))
(define usual-letters (hasheq 'bold 'off 'italic 'off 'caps 'off 'small-caps 'off 'strike 'off 'hidden 'off 'color "AUTO" 'underline 'off 'fill "AUTO" 'position "baseline"))
;; The attributes of style:text-properties that say so. face: a font's name -> that of its declaration.
(define (letters->attributes key v face)
  (define (for-all-scripts name v) (list (cons (string->symbol (string-append "fo:" name)) v) (cons (string->symbol (string-append "style:" name "-asian")) v)
                                         (cons (string->symbol (string-append "style:" name "-complex")) v)))
  (define on? (eq? v 'on))
  (case key
    [(font) (list (cons 'style:font-name (face v)))]
    [(bold) (for-all-scripts "font-weight" (if on? "bold" "normal"))]
    [(italic) (for-all-scripts "font-style" (if on? "italic" "normal"))]
    [(size) (for-all-scripts "font-size" (as-points (/ v 2)))]
    [(caps) (list (cons 'fo:text-transform (if on? "uppercase" "none")))]
    [(small-caps) (list (cons 'fo:font-variant (if on? "small-caps" "normal")))]
    [(strike) (if on? '((style:text-line-through-style . "solid") (style:text-line-through-type . "single")) '((style:text-line-through-style . "none") (style:text-line-through-type . "none")))]
    [(hidden) (list (cons 'text:display (if on? "none" "true")))]
    [(color) (if (string=? v "AUTO") '((style:use-window-font-color . "true")) (list (cons 'fo:color (string-append "#" (string-downcase v)))))]
    [(underline) (if on? '((style:text-underline-style . "solid") (style:text-underline-width . "auto") (style:text-underline-color . "font-color")) '((style:text-underline-style . "none")))]
    [(fill) (list (cons 'fo:background-color (if (string=? v "AUTO") "transparent" (string-append "#" (string-downcase v)))))]
    [else (list (cons 'style:text-position (case v [("superscript") "super 58%"] [("subscript") "sub 58%"] [else "0% 100%"])))]))

;; ---- a paragraph's words ----------------------------------------------------------------------------

;; One piece of a paragraph. what: a string, an element, 'page, or 'break for a deleted end of a paragraph. styles: of the spans round it, the outermost first; #f for a mark, which has none of its own.
;; link: a w:hyperlink, or #f. inserted, deleted: (list author time) or #f.
(struct piece (what styles link inserted deleted))
(define (mark? p) (not (piece-styles p)))

(define (same-person? a b)
  (define (its who) (list (or (first who) "") (plain-time (second who))))
  (if (and a b) (equal? (its a) (its b)) (not (or a b))))
(define (plain-time s) (regexp-replace #rx"Z$" (or s "") ""))       ; as Word writes it: the time where the person is, though it says Greenwich

;; Spaces that a reader would take for one, or for none, become text:s. -> the pieces, each with a list for what it is
(define (with-spaces pieces)
  (define-values (made _space?)
    (for/fold ([made '()] [space? #t]) ([p (in-list pieces)])
      (define what (piece-what p))
      (cond
        [(string? what) (define-values (its after) (spaced what space?)) (values (cons (struct-copy piece p [what its]) made) after)]
        [else (values (cons (struct-copy piece p [what (list what)]) made) (if (mark? p) space? (named? what 'text:tab 'text:line-break)))])))
  ;; one at the end counts for nothing either
  (define-values (marks others) (splitf-at made mark?))
  (reverse
   (append marks
           (cond [(and (pair? others) (last* (piece-what (first others)))) =>
                  (lambda (l) (if (and (string? l) (string-suffix? l " "))
                                  (let ([head (substring l 0 (sub1 (string-length l)))])
                                    (cons (struct-copy piece (first others) [what (append (drop-right (piece-what (first others)) 1) (if (string=? head "") '() (list head)) (list (x 'text:s '() '())))]) (rest others)))
                                  others))]
                 [else others]))))
(define (last* l) (and (pair? l) (last l)))
(define (spaced s space?)
  (for/fold ([out '()] [space? space?] #:result (values (reverse out) space?)) ([t (in-list (regexp-match* #rx" +|[^ ]+" s))])
    (cond
      [(char=? (string-ref t 0) #\space)
       (define n (string-length t))
       (define many (if space? n (sub1 n)))
       (define with-one (if space? out (put-letters " " out)))
       (values (if (zero? many) with-one (cons (x 'text:s (if (= many 1) '() (list (cons 'text:c (digits many)))) '()) with-one)) #t)]
      [else (values (put-letters t out) #f)])))
(define (put-letters s out) (if (and (pair? out) (string? (first out))) (cons (string-append (first out) s) (rest out)) (cons s out)))

;; Pieces with lists for what they are -> what is in the paragraph. link->x: a w:hyperlink and what is in it -> text:a.
(define (nested pieces link->x)
  (define (same-run l key same?)
    (define k (key (first l)))
    (splitf-at l (lambda (p) (same? (key p) k))))
  ;; a mark stands in the spans that both its neighbours are in
  (define (settled l)
    (define v (list->vector l))
    (define n (vector-length v))
    (define (near i step) (let loop ([j (+ i step)]) (cond [(not (< -1 j n)) '()] [(mark? (vector-ref v j)) (loop (+ j step))] [else (piece-styles (vector-ref v j))])))
    (for/list ([p (in-vector v)] [i (in-naturals)]) (if (mark? p) (struct-copy piece p [styles (take-common-prefix (near i -1) (near i 1))]) p)))
  (define (spans l)
    (cond
      [(null? l) '()]
      [(null? (piece-styles (first l))) (append (piece-what (first l)) (spans (rest l)))]
      [else
       (define-values (its others) (same-run l (lambda (p) (and (pair? (piece-styles p)) (first (piece-styles p)))) equal?))
       (cons (x 'text:span (list (cons 'text:style-name (first (piece-styles (first its))))) (joined (spans (map (lambda (p) (struct-copy piece p [styles (rest (piece-styles p))])) its))))
             (spans others))]))
  (let loop ([l (settled pieces)])
    (cond
      [(null? l) '()]
      [else
       (define-values (its others) (same-run l piece-link eq?))
       (define link (piece-link (first its)))
       (define inside (joined (spans its)))
       (append (if link (list (link->x link inside)) inside) (loop others))])))
(define (joined kids)
  (reverse (for/fold ([out '()]) ([k (in-list kids)]) (cond [(string? k) (if (string=? k "") out (put-letters k out))] [else (cons k out)]))))

;; ---- writing ----------------------------------------------------------------------------------------

;; A list or an item of one that is being written. key: the element of the file that it is, or what else makes it that one. kids: the last first. words?: whether an
;; item has a paragraph already.
(struct frame (tag [attributes #:mutable] key [kids #:mutable] [words? #:mutable]))
(define (add! f k) (set-frame-kids! f (cons k (frame-kids f))))
(define (finished e)
  (define (all kids) (map (lambda (k) (if (string? k) k (finished k))) kids))
  (cond [(frame? e) (x (frame-tag e) (frame-attributes e) (all (reverse (frame-kids e))))]
        [(x? e) (let ([kids (all (x-kids e))]) (if (andmap eq? kids (x-kids e)) e (struct-copy x e [kids kids])))]
        [else e]))

(define (written original base word)
  (define f (open-odf original 'text))
  (define root (office-tree f "content.xml" content-most))
  (define-values (st _masters) (read-styles f (element root 'office:automatic-styles) (element root 'office:font-face-decls)))
  (define-values (was is) (values (side-of base) (side-of word)))
  (when (for/or ([p (in-list (all-named (kid (side-document is) 'w:body) 'w:pPr))]) (kid p 'w:sectPr)) (cannot "sections with pages of their own can only be made in LibreOffice"))
  (define pictures (make-hash))        ; name -> bytes, of those that are new
  (define-values (new-root new-common) (rewritten root st was is pictures))
  (define tree (with-more (or (styles-root st) (x 'office:document-styles '((office:version . "1.3")) '())) 'office:styles new-common '(office:automatic-styles office:master-styles)))
  (define new-tree (with-stories tree (masters-of root st) base word pictures))
  (define-values (same-text? same-styles?) (values (equal? new-root root) (or (eq? new-tree (styles-root st)) (and (null? new-common) (eq? new-tree tree)))))
  (if (and same-text? same-styles?) original (packed f (and (not same-text?) new-root) (and (not same-styles?) new-tree) pictures)))

;; ---- pages, headers and footers ---------------------------------------------------------------------

;; styles.xml with the headers, the footers and the pages of the document.
(define (with-stories tree its-masters base word pictures)
  (define-values (first-master next only?) (values (masters-first its-masters) (masters-next its-masters) (masters-only? its-masters)))
  (define-values (was is) (values (section-of (side-of base)) (section-of (side-of word))))
  (define-values (stories-was stories-is) (values (stories-in base) (stories-in word)))
  (define (first-page? section) (and (kid section 'w:titlePg) #t))
  (define ends-first? (and (first-page? was) (not (first-page? is))))
  (when (and next ends-first?) (cannot "its first page is of a kind of its own, which can only be changed in LibreOffice"))
  (define (others section) (filter (lambda (e) (not (named? e 'w:pgSz 'w:pgMar 'w:titlePg 'w:headerReference 'w:footerReference))) (x-elements section)))
  (unless (equal? (others was) (others is)) (cannot "columns and the numbers that pages begin with can only be changed in LibreOffice"))
  (define olds (stories-of its-masters))
  (define (root-of p path) (let ([xd (and path (package-xdoc p path))]) (and xd (xdoc-root xd))))
  (define (same? path) (and (equal? (root-of base path) (root-of word path)) (equal? (story-links base path) (story-links word path))))
  (define (story-links p path) (side-links (story-side p path)))

  (define (name-for kind type master)
    (define names (for/list ([n (in-list story-names)] #:when (equal? (cdr n) (cons kind type))) (car n)))
    ;; as the file says it, where it does
    (or (and master (for/first ([n (in-list names)] #:when (element master n)) n))
        (if (and (eq? type 'first) master (or (element master 'loext:header-first) (element master 'loext:footer-first))) (last names) (first names))))
  ;; what is to be in the master pages: (list master element's-name new-element), and the tree with the styles that this takes
  (define-values (with-styles changes)
    (for*/fold ([tree tree] [changes '()])
               ([kind (in-list '(header footer))] [type (in-list '(default first even))]
                [path (in-value (hash-ref stories-is (cons kind type) #f))] #:when path)
      (define-values (old number) (let ([i (index-where olds (lambda (s) (and (eq? (file-story-kind s) kind) (eq? (file-story-type s) type))))]) (values (and i (list-ref olds i)) (and i (add1 i)))))
      (define old-path (and old (string-append "word/" (story-part-name old number) ".xml")))
      (define ours? (equal? path old-path))
      (define all-others (hash-ref stories-is (cons kind 'default) #f))
      (cond
        ;; one that these pages have from all others is written when it is not the same any longer
        [(and ours? (same? path) (not (and (file-story-borrowed? old) (not (and all-others (same? all-others)))))) (values tree changes)]
        [(and ours? (file-story-borrowed? old) (equal? (root-of word path) (root-of word all-others))) (values tree changes)]
        [else
         (when (and old (story-locked? (file-story-element old))) (cannot "a header or footer with a list, a note or parts beside each other can only be changed in LibreOffice"))
         (define element-was (if (and ours? old) (file-story-element old) (x 'style:header '() '())))
         (define-values (new-tree kids) (with-story tree element-was (story-side base (and ours? path)) (story-side word path) pictures))
         (define master (if (and next (eq? type 'first)) first-master (or next first-master)))
         (define name (if (and old (not (file-story-borrowed? old))) (x-name (file-story-element old)) (name-for kind (if next 'default type) master)))
         (values new-tree (cons (list master name (x name (if (and old (not (file-story-borrowed? old))) (x-attrs (file-story-element old)) '()) kids)) changes))])))
  (define (blank kind)
    (define style (if (eq? kind 'header) "Header" "Footer"))
    (define there? (for/or ([e (in-list (let ([c (element with-styles 'office:styles)]) (if c (x-elements c) '())))]) (equal? (x-attr e 'style:name) style)))
    (list (x 'text:p (if there? (list (cons 'text:style-name style)) '()) '())))
  (define master-page (x 'style:master-page '((style:name . "Standard")) '()))
  (define (renewed master)
    (define its (reverse (for/list ([c (in-list changes)] #:when (eq? (first c) master)) (rest c))))
    (define start (or master master-page))
    (define with-its
      (for/fold ([e start]) ([c (in-list its)]) (struct-copy x e [kids (append (filter (lambda (k) (not (named? k (first c)))) (x-kids e)) (list (second c)))])))
    (define (has? e kind type) (for/or ([n (in-list story-names)]) (and (equal? (cdr n) (cons kind type)) (element e (car n)) #t)))
    (define (add e kind type) (if (has? e kind type) e (struct-copy x e [kids (append (x-kids e) (list (x (name-for kind type master) '() (blank kind))))])))
    (define first-pages
      (cond [next with-its]
            [ends-first? (struct-copy x with-its [kids (filter (lambda (k) (not (and (x? k) (let ([n (assq (x-name k) story-names)]) (and n (eq? (cddr n) 'first)))))) (x-kids with-its))])]
            [(and (first-page? is) (not (first-page? was))) (for/fold ([e with-its]) ([kind (in-list '(header footer))] #:when (has? e kind 'default)) (add e kind 'first))]
            [else with-its]))
    ;; one for some pages needs one for all others
    (define whole (for/fold ([e first-pages]) ([kind (in-list '(header footer))] #:when (or (has? e kind 'first) (has? e kind 'even))) (add e kind 'default)))
    (define (place k) (or (and (x? k) (index-where story-names (lambda (n) (eq? (car n) (x-name k))))) (length story-names)))
    (if (eq? whole start) start (struct-copy x whole [kids (sort (x-kids whole) < #:key place)])))

  (define (numbers section) (for*/list ([p (in-list '((w:pgSz w:w) (w:pgSz w:h) (w:pgMar w:top) (w:pgMar w:bottom) (w:pgMar w:left) (w:pgMar w:right)))]) (abs (or (int (x-attr* (kid section (first p)) (second p))) 0))))
  (define pages-changed? (not (equal? (numbers was) (numbers is))))
  (when (and pages-changed? (not only?)) (cannot "it has pages of more than one kind, and these can only be changed in LibreOffice"))
  (define its (if next (list first-master next) (list first-master)))
  (define with-pages
    (for/fold ([tree with-styles]) ([master (in-list its)])
      (define new (renewed master))
      (define (there? m) (map (lambda (header?) (positive? (story-height m #f header?))) '(#t #f)))
      (define layout? (or pages-changed? (not (equal? (there? master) (there? new)))))
      (cond
        [(and master (eq? new master) (not layout?)) tree]
        [else
         (define-values (tree* final)
           (if layout? (with-layout tree master new (numbers (if pages-changed? is (page-of master tree)))) (values tree new)))
         (define all (or (element tree* 'office:master-styles) (x 'office:master-styles '() '())))
         (with-child tree* (struct-copy x all [kids (if (memq master (x-kids all)) (map (lambda (k) (if (eq? k master) final k)) (x-kids all)) (append (x-kids all) (list final)))]) '())])))
  with-pages)

(define (x-attr* e name) (and e (x-attr e name)))
;; e with this one in the place of its child of the same name, or before the first of `before`.
(define (with-child e new before)
  (define old (element e (x-name new)))
  (cond [old (struct-copy x e [kids (map (lambda (k) (if (eq? k old) new k)) (x-kids e))])]
        [else (define-values (a b) (splitf-at (x-kids e) (lambda (k) (not (named?* k before)))))
              (struct-copy x e [kids (append a (list new) b)])]))
(define (named?* k names) (and (x? k) (memq (x-name k) names) #t))
(define (with-more e name more before)       ; e with these put in its child of this name
  (define its (element e name))
  (if (null? more) e (with-child e (if its (struct-copy x its [kids (append (x-kids its) more)]) (x name '() more)) before)))

;; What a header or footer is written as, and styles.xml with the styles that this takes.
(define (with-story tree e was is pictures)
  (define-values (_own st) (styles-in tree #f #f))
  (define-values (new-root new-common) (rewritten (story-root e tree) st was is pictures))
  (define text (element new-root 'office:body 'office:text))
  (when (element text 'text:tracked-changes) (cannot "changes in headers and footers cannot be tracked"))
  (define with-common (with-more tree 'office:styles new-common '(office:automatic-styles office:master-styles)))
  (values (for/fold ([tree with-common]) ([name (in-list '(office:font-face-decls office:automatic-styles))] [before (in-list '((office:styles office:automatic-styles office:master-styles) (office:master-styles)))])
            (define its (element new-root name))
            (if (or (not its) (null? (x-kids its)) (eq? its (element tree name))) tree (with-child tree its before)))
          (x-kids text)))

;; The page of a master page made anew, in twips: width, height, top, bottom, left and right, where the text is. was: the master page as it was, or #f.
(define (with-layout tree was new wanted)
  (define automatic (or (element tree 'office:automatic-styles) (x 'office:automatic-styles '() '())))
  (define old (layout-of was tree))
  (define-values (width height top bottom left right) (apply values wanted))
  (define properties (or (and old (element old 'style:page-layout-properties)) (x 'style:page-layout-properties '() '())))
  (define before (if old (for/hasheq ([name (in-list '(fo:margin-top fo:margin-bottom))]) (values name (points (or (x-attr properties name) (x-attr properties 'fo:margin))))) (hasheq)))
  ;; the header stands between the margin and the text, and its height is with the space to the text. -> the margin and the properties of the header, or #f
  (define (side header? to-text)
    (define-values (style margin gap-name) (if header? (values 'style:header-style 'fo:margin-top 'fo:margin-bottom) (values 'style:footer-style 'fo:margin-bottom 'fo:margin-top)))
    (define T (/ to-text 20))
    (define-values (was? now?) (values (and was (positive? (story-height was old header?))) (positive? (story-height new #f header?))))
    (define its (and old (element old style 'style:header-footer-properties)))
    (cond
      [(not now?) (values T #f)]
      [else
       (define wanted-margin (if (and was? (hash-ref before margin #f)) (hash-ref before margin) (/ T 2)))
       (define its-margin (max 0 (min wanted-margin (- T 12))))
       (define its-height (- T its-margin))
       (define gap (max 0 (min (- its-height 12) (or (and its (points (x-attr its gap-name))) 14.2))))
       (values its-margin
               (x style (if (and old (element old style)) (x-attrs (element old style)) '())
                  (list (x 'style:header-footer-properties
                           (for/fold ([as (if its (without (x-attrs its) 'svg:height) '((fo:margin-left . "0pt") (fo:margin-right . "0pt")))]) ([a (in-list (list (cons 'fo:min-height (as-points its-height)) (cons gap-name (as-points gap))))])
                             (with-attribute as (car a) (cdr a)))
                           (if its (x-kids its) '())))))]))
  (define-values (margin-top header) (side #t top))
  (define-values (margin-bottom footer) (side #f bottom))
  (define turned? (let ([b (and old (points (x-attr properties 'fo:page-width)))] [h (and old (points (x-attr properties 'fo:page-height)))]) (not (and b h (eq? (> b h) (> width height))))))
  (define new-properties
    (struct-copy x properties
                 [attrs (for/fold ([as (without (x-attrs properties) 'fo:margin)])
                                  ([a (in-list (append (list (cons 'fo:page-width (as-points (/ width 20))) (cons 'fo:page-height (as-points (/ height 20)))
                                                             (cons 'fo:margin-top (as-points margin-top)) (cons 'fo:margin-bottom (as-points margin-bottom))
                                                             (cons 'fo:margin-left (as-points (/ left 20))) (cons 'fo:margin-right (as-points (/ right 20))))
                                                       (if turned? (list (cons 'style:print-orientation (if (> width height) "landscape" "portrait"))) '())))])
                          (with-attribute as (car a) (cdr a)))]))
  (define names (for/hash ([e (in-list (x-elements automatic))]) (values (x-attr e 'style:name "") #t)))
  ;; one that other master pages have too stays theirs
  (define shared? (and old (> (count (lambda (m) (equal? (x-attr m 'style:page-layout-name) (x-attr old 'style:name))) (let ([m (element tree 'office:master-styles)]) (if m (x-elements m) '()))) 1)))
  (define name (if (and old (not shared?)) (x-attr old 'style:name) (for/first ([i (in-naturals 1)] #:unless (hash-ref names (format "Mpm~a" i) #f)) (format "Mpm~a" i))))
  (define layout
    (for/fold ([e (struct-copy x (or old (x 'style:page-layout '() '())) [attrs (with-attribute (if old (x-attrs old) '()) 'style:name name)])])
              ([k (in-list (list new-properties header footer))] [after (in-list '((style:header-style style:footer-style) (style:footer-style) ()))] #:when k)
      (with-child e k after)))
  (values (with-child tree (struct-copy x automatic [kids (if (and old (not shared?)) (map (lambda (k) (if (eq? k old) layout k)) (x-kids automatic)) (append (x-kids automatic) (list layout)))]) '(office:master-styles))
          (struct-copy x new [attrs (with-attribute (x-attrs new) 'style:page-layout-name name)])))

;; ---- a text -----------------------------------------------------------------------------------------

(define (all-named e name) (append* (for/list ([k (in-list (x-elements e))]) (if (eq? (x-name k) name) (list k) (all-named k name)))))
;; The outermost element with the text as it is now, and the styles for people that it takes. New pictures are put in `pictures`. It is the same one, or an equal one, when nothing is changed.
;; The numbers of pages that a field says.
(define (page-field code)
  (case (let ([words (string-split (or code ""))]) (and (pair? words) (string-upcase (first words))))
    [("PAGE") (x 'text:page-number '((text:select-page . "current")) '())]
    [("NUMPAGES") (x 'text:page-count '() '())]
    [else #f]))
;; Such fields that are in runs, from a mark for their begin to one for their end, each as one element with its result in it.
(define (simple-fields kids)
  (define (mark r) (and (named? r 'w:r) (let ([c (kid r 'w:fldChar)]) (and c (x-attr c 'w:fldCharType)))))
  (define (mark-is? type) (lambda (r) (equal? (mark r) type)))
  (cond
    [(null? kids) '()]
    [((mark-is? "begin") (first kids))
     (define-values (inside after) (splitf-at (rest kids) (lambda (r) (and (named? r 'w:r) (not (member (mark r) '("begin" "end")))))))
     (define-values (code result) (splitf-at inside (lambda (r) (not ((mark-is? "separate") r)))))
     (define instruction (string-append* (append* (map (lambda (r) (map x-text (x-kids-named r 'w:instrText))) code))))
     (if (and (pair? after) ((mark-is? "end") (first after)) (pair? result) (pair? (rest result)) (page-field instruction))
         (cons (x 'w:fldSimple (list (cons 'w:instr instruction)) (rest result)) (simple-fields (rest after)))
         (cons (first kids) (simple-fields (rest kids))))]
    [else (cons (first kids) (simple-fields (rest kids)))]))
(define (rewritten root its-styles was is pictures)
  (define text (element root 'office:body 'office:text))
  (define st its-styles)               ; with those that are new
  (define-values (elements numbers) (numbered root))
  (define (its-element e [name 'odf:n])
    (define n (int (x-attr e name)))
    (and (exact-nonnegative-integer? n) (< n (vector-length elements)) (vector-ref elements n)))
  (define parents (make-hasheq))
  (for* ([e (in-vector elements)] [k (in-list (x-kids e))] #:when (x? k)) (hash-set! parents k e))
  (define (in-any? e name) (let up ([e (hash-ref parents e #f)]) (and e (or (eq? (x-name e) name) (up (hash-ref parents e #f))))))

  ;; ---- what the file has already

  (define texts (make-hasheq))         ; an element -> the w:p's that it gave
  (define tables (make-hasheq))
  (define cells (make-hasheq))
  (define links (make-hasheq))
  (define drawings (make-hasheq))      ; frame -> how wide and high its picture was, and what it said, as picture-in gives them
  (define fields (make-hasheq))
  (define seen-lists (make-hash))      ; (cons outermost list's element, w:numId)
  (define (look-inline! e)
    (for ([k (in-list (x-elements e))])
      (case (x-name k)
        [(w:drawing) (let ([e (its-element k)] [found (picture-in k)]) (when (and e found) (hash-set! drawings e (rest found))))]
        [(w:hyperlink) (hash-set! links (its-element k) (link-target was k)) (look-inline! k)]
        [(w:fldSimple) (hash-set! fields (its-element k) (x-text k))]
        [(w:ins w:del w:r) (look-inline! k)]
        [else (void)])))
  (define (look! kids)
    (for ([i (in-list (grouped kids))])
      (cond
        [(list? i)
         (define e (its-element (last i)))
         (when e (hash-set! texts e i))
         (define item (its-element* (first i) 'odf:item))
         (define-values (num _level) (number-of (first i)))
         (when (and item num) (hash-set! seen-lists (cons (first (list-path item)) num) #t))
         (for-each look-inline! i)]
        [(named? i 'w:tbl)
         (when (its-element i) (hash-set! tables (its-element i) i))
         (for* ([r (in-list (x-kids-named i 'w:tr))] [c (in-list (x-kids-named r 'w:tc))])
           (when (its-element c) (hash-set! cells (its-element c) c))
           (look! (x-kids c)))]
        [else (void)])))
  (define (its-element* p name) (let ([k (kid (kid p 'w:pPr) name)]) (and k (its-element k 'w:val))))
  (define (number-of p)
    (define numbering (kid (kid p 'w:pPr) 'w:numPr))
    (define id (val numbering 'w:numId))
    (values (and id (not (equal? id "0")) id) (or (int (val numbering 'w:ilvl)) 0)))
  (define (link-target s link) (cond [(x-attr link 'w:anchor) => (lambda (a) (string-append (hash-ref (side-links s) (x-attr link 'r:id) "") "#" a))] [else (hash-ref (side-links s) (x-attr link 'r:id) "")]))
  ;; The lists and items round an item, the outermost first, and the item.
  (define (list-path item)
    (let up ([e item] [path '()]) (if (named? e 'text:list 'text:list-item 'text:list-header) (up (hash-ref parents e #f) (cons e path)) path)))
  (look! (x-kids (kid (side-document was) 'w:body)))
  (for* ([root (in-list (list (side-footnotes was) (side-endnotes was)))] #:when root [n (in-list (x-elements root))]) (look! (x-kids n)))

  ;; ---- tracked changes: what is open where

  (define change-list (element text 'text:tracked-changes))
  (define region-id (lambda (r) (or (x-attr r 'xml:id) (x-attr r 'text:id) "")))
  (define regions (for/hash ([r (in-list (if change-list (x-elements change-list) '()))]) (values (region-id r) r)))
  (define (insertion? id) (let ([r (hash-ref regions id #f)]) (and r (element r 'text:insertion) #t)))
  (define (region-person r)
    (define info (for/or ([k (in-list (x-elements r))]) (element k 'office:change-info)))
    (define (said name) (let ([e (element info name)]) (if e (x-text e) "")))
    (list (said 'dc:creator) (said 'dc:date)))
  (define any-insertion? (for/or ([id (in-hash-keys regions)]) (insertion? id)))
  ;; element -> which insertions are open before it and after it, the innermost first, and which begin in it
  (define-values (open-before open-after begun-in) (values (make-hasheq) (make-hasheq) (make-hasheq)))
  (when any-insertion?
    (void
     (let scan ([e text] [open '()])
       (define begun '())
       (define end
         (for/fold ([open open]) ([k (in-list (x-kids e))] #:when (and (x? k) (not (eq? k change-list))))
           (hash-set! open-before k open)
           (define id (x-attr k 'text:change-id ""))
           (define after
             (case (x-name k)
               [(text:change-start) (if (insertion? id) (begin (set! begun (cons id begun)) (cons id open)) open)]
               [(text:change-end) (remove id open)]
               [(text:note) (scan k '()) open]
               [else (scan k open)]))
           (hash-set! open-after k after)
           (set! begun (append (hash-ref begun-in k '()) begun))
           after))
       (hash-set! begun-in e begun)
       end)))
  (define open '())
  (define used-regions (make-hash))
  (define new-regions '())             ; the last first
  (define people (make-hash))          ; id of a new region -> whose
  (define region-ids (make-hash (map (lambda (id) (cons id #t)) (hash-keys regions))))
  (define (person-of id) (or (hash-ref people id #f) (region-person (hash-ref regions id))))
  (define (new-region! kind person kids)
    (define id (let next ([n (add1 (hash-count region-ids))]) (let ([id (format "ct~a" n)]) (if (hash-ref region-ids id #f) (next (add1 n)) id))))
    (hash-set! region-ids id #t)
    (hash-set! people id person)
    (set! new-regions
          (cons (x 'text:changed-region (list (cons 'xml:id id) (cons 'text:id id))
                   (list (x kind '() (cons (x 'office:change-info '() (list (x 'dc:creator '() (list (or (first person) ""))) (x 'dc:date '() (list (plain-time (second person)))))) kids))))
                new-regions))
    id)
  (define (change-mark name id) (x name (list (cons 'text:change-id id)) '()))
  ;; The marks after which what comes is inserted by this person, or by nobody.
  (define (switch! person)
    (cond
      [(if (null? open) (not person) (same-person? person (person-of (first open)))) '()]
      [else
       (define ends (map (lambda (id) (change-mark 'text:change-end id)) open))
       (define id
         (and person
              (or (for/first ([r (in-list (if change-list (x-elements change-list) '()))]
                              #:when (and (insertion? (region-id r)) (not (hash-ref used-regions (region-id r) #f)) (same-person? person (region-person r))))
                    (region-id r))
                  (new-region! 'text:insertion person '()))))
       (when id (hash-set! used-regions id #t))
       (set! open (if id (list id) '()))
       (append ends (if id (list (change-mark 'text:change-start id)) '()))]))
  (define (can-stay? e)
    (or (and (not any-insertion?) (null? open))
        (and (equal? open (hash-ref open-before e '())) (not (ormap (lambda (id) (hash-ref used-regions id #f)) (hash-ref begun-in e '()))))))
  (define (stay! e)
    (for ([id (in-list (hash-ref begun-in e '()))]) (hash-set! used-regions id #t))
    (when any-insertion? (set! open (hash-ref open-after e '())))
    (kept e))

  ;; ---- elements that stay but for what is changed deep in them, such as a comment's words

  (define instead (make-hasheq))       ; element -> the one in its place
  (define (kept e)
    (if (hash-empty? instead)
        e
        (let look ([e e])
          (or (hash-ref instead e #f)
              (let ([kids (map (lambda (k) (if (x? k) (look k) k)) (x-kids e))]) (if (andmap eq? kids (x-kids e)) e (struct-copy x e [kids kids])))))))

  ;; ---- styles

  (define automatic (element root 'office:automatic-styles))
  (define style-names (make-hash))
  (for ([e (in-list (append (if automatic (x-elements automatic) '())
                            (append* (for/list ([name (in-list '(office:styles office:automatic-styles office:master-styles))]) (let ([e (element (styles-root st) name)]) (if e (x-elements e) '()))))))])
    (hash-set! style-names (x-attr e 'style:name "") #t))
  (define known-styles (make-hash))    ; one without its name -> its name
  (define (nameless e) (x (x-name e) (sort (without (x-attrs e) 'style:name) symbol<? #:key car) (x-kids e)))
  (for ([e (in-list (if automatic (x-elements automatic) '()))] #:when (named? e 'style:style)) (hash-ref! known-styles (nameless e) (x-attr e 'style:name "")))
  (define new-styles '())              ; the last first
  (define (new-name prefix)
    (define name (for/first ([i (in-naturals 1)] #:unless (hash-ref style-names (string-append prefix (digits i)) #f)) (string-append prefix (digits i))))
    (hash-set! style-names name #t)
    name)
  ;; The name of an automatic style like this one, a new one if there is none.
  (define (style! prefix e)
    (hash-ref! known-styles (nameless e)
               (lambda ()
                 (define name (new-name prefix))
                 (set! new-styles (cons (struct-copy x e [attrs (cons (cons 'style:name name) (without (x-attrs e) 'style:name))]) new-styles))
                 name)))
  (define new-faces '())
  (define faces (make-hash))
  (define (face! family)
    (hash-ref! faces family
               (lambda ()
                 (define own (element root 'office:font-face-decls))
                 (define (find e) (and e (for/or ([k (in-list (x-elements e))]) (and (equal? (font-of st (hasheq 'style:text-properties (hasheq 'style:font-name (x-attr k 'style:name "")))) family) k))))
                 (define its (find own))
                 (define shared (and (not its) (find (element (styles-root st) 'office:font-face-decls))))
                 (cond [its (x-attr its 'style:name)]
                       [else (define face (or shared (x 'style:font-face (list (cons 'style:name family) (cons 'svg:font-family (if (regexp-match? #rx"[^A-Za-z0-9-]" family) (string-append "'" (string-replace family "'" "") "'") family))) '())))
                             (set! new-faces (cons face new-faces))
                             (x-attr face 'style:name)]))))
  (define (style-element family name properties) (x 'style:style (list (cons 'style:name name) (cons 'style:family family)) properties))

  ;; A run's w:rPr in a paragraph of this style -> the styles of its spans.
  (define letters-memo (make-hash))
  (define (letters-styles rpr own)
    (hash-ref! letters-memo (cons rpr own)
               (lambda ()
                 (define spans (string-split (or (val rpr 'odf:style) "")))
                 (define changed (changed-letters rpr own spans))
                 (if (null? changed) spans (append spans (list (style! "T" (style-element "text" "" (list (x 'style:text-properties changed '()))))))))))
  ;; What is said of a run that its paragraph and its spans do not say already, as attributes.
  (define (changed-letters rpr own spans)
    (define now (letters-of (if rpr (x-elements rpr) '())))
    (define before (letters-of (span-properties st own spans)))
    (define common (common-letters own))
    (append*
     (for/list ([key (in-list '(font bold italic caps small-caps strike hidden color size underline fill position))])
       (define-values (a b) (values (hash-ref before key #f) (hash-ref now key #f)))
       (define v (or b (hash-ref common key #f) (hash-ref usual-letters key #f)))
       (if (or (equal? a b) (not v)) '() (letters->attributes key v face!)))))
  (define (common-letters own)          ; what the paragraph's common style says
    (define name (common-style st own))
    (define usual (kid (kid (kid (side-styles was) 'w:docDefaults) 'w:rPrDefault) 'w:rPr))
    (letters-of (for/fold ([all (if usual (x-elements usual) '())]) ([e (in-list (reverse (style-chain st "paragraph" name)))])
                  (define its (letters->properties st e (style-look st "paragraph" name)))
                  (append its (filter (lambda (o) (not (memq (x-name o) (map x-name its)))) all)))))

  ;; Styles of the document that the file has not: those that a command put there (rackmac-docx/looks.rkt). They go among the styles for people.
  (define new-common '())
  (define common-memo (make-hash))
  (define (common-name! id)
    (cond
      [(not id) #f]
      [(pair? (style-chain st "paragraph" id)) id]
      [else
       (hash-ref! common-memo id
                  (lambda ()
                    (define e (hash-ref word-styles id #f))
                    (define word-name (or (val e 'w:name) id))
                    (define shown (case (string-downcase word-name) [("footnote text") "Footnote"] [("endnote text") "Endnote"] [else (string-append (string-upcase (substring word-name 0 1)) (substring word-name 1))]))
                    (define name (regexp-replace* #rx"[^A-Za-z0-9]" shown (lambda (c) (string-append "_" (number->string (char->integer (string-ref c 0)) 16) "_"))))
                    (cond
                      [(pair? (style-chain st "paragraph" name)) name]
                      [else
                       (define level (int (val (kid e 'w:pPr) 'w:outlineLvl)))
                       (define parent (for/first ([p (in-list (list (and level "Heading") "Standard"))] #:when (and p (pair? (style-chain st "paragraph" p)))) p))
                       (define-values (its-paragraph _break) (paragraph-attributes (kid e 'w:pPr) '()))
                       (define new
                         (x 'style:style (append (list (cons 'style:name name)) (if (string=? name shown) '() (list (cons 'style:display-name shown))) (list '(style:family . "paragraph"))
                                                           (if parent (list (cons 'style:parent-style-name parent)) '())
                                                           (if level (list (cons 'style:default-outline-level (digits (add1 level)))) '()) '((style:class . "text")))
                                      (append (let ([stops (stops-now id #f)])
                                                (define tabs (if (equal? stops (tab-stops st parent)) '() (list (stops->x stops))))
                                                (if (and (null? its-paragraph) (null? tabs)) '() (list (x 'style:paragraph-properties its-paragraph tabs))))
                                              (let ([its (append* (for/list ([(key v) (in-hash (letters-of (let ([r (kid e 'w:rPr)]) (if r (x-elements r) '()))))]) (letters->attributes key v face!)))])
                                                (if (null? its) '() (list (x 'style:text-properties its '())))))))
                       (set! new-common (cons new new-common))
                       (set! st (styles-with st new #t))
                       name])))]))
  ;; The heading level that a style gives: what it says itself or the nearest of those that it is based on, as Word has it.
  (define word-styles (for/hash ([s (in-list (if (side-styles is) (x-kids-named (side-styles is) 'w:style) '()))]) (values (x-attr s 'w:styleId) s)))
  (define (style-level id)
    (define level
      (let up ([id id] [seen '()])
        (define e (and id (not (member id seen)) (hash-ref word-styles id #f)))
        (and e (or (int (val (kid e 'w:pPr) 'w:outlineLvl)) (up (val e 'w:basedOn) (cons id seen))))))
    (cond [level (and (<= 0 level 5) (add1 level))]
          [(regexp-match #px"^[Hh]eading ([1-6])$" (or (val (hash-ref word-styles id #f) 'w:name) "")) => (lambda (m) (int (second m)))]
          [else #f]))

  ;; What w:pPr says of the paragraph that the elements `before` do not: attributes of style:paragraph-properties, #f for one that goes.
  (define (paragraph-attributes ppr before #:indents? [indents? #t])
    (define (its what name attribute) (let ([e (findf (lambda (k) (named? k name)) what)]) (and e (x-attr e attribute))))
    (define now (if ppr (x-elements ppr) '()))
    (define (differs name attribute to value)
      (define-values (a b) (values (its before name attribute) (its now name attribute)))
      (if (equal? a b) '() (list (cons to (and b (value b))))))
    (define (hanging what) (or (its what 'w:ind 'w:hanging) (let ([v (int (its what 'w:ind 'w:firstLine))]) (and v (digits (- v))))))
    (values
     (append (differs 'w:jc 'w:val 'fo:text-align (lambda (v) (case v [("center") "center"] [("right" "end") "end"] [("both" "distribute") "justify"] [else "start"])))
             (differs 'w:spacing 'w:before 'fo:margin-top from-twips)
             (differs 'w:spacing 'w:after 'fo:margin-bottom from-twips)
             (if indents?
                 (append (differs 'w:ind 'w:left 'fo:margin-left from-twips) (differs 'w:ind 'w:right 'fo:margin-right from-twips)
                         (if (equal? (hanging before) (hanging now)) '() (list (cons 'fo:text-indent (and (hanging now) (as-points (/ (- (or (int (hanging now)) 0)) 20)))))))
                 '())
             (if (kid ppr 'w:keepNext) '((fo:keep-with-next . "always")) '()))
     (kid ppr 'w:pageBreakBefore)))

  ;; The places of tabs that a w:pPr with this style comes to, as tab-stops in as-word.rkt has them.
  (define (stops-now id ppr)
    (define (over stops ppr)
      (for/fold ([stops stops]) ([t (in-list (let ([tabs (kid ppr 'w:tabs)]) (if tabs (x-kids-named tabs 'w:tab) '())))] #:when (int (x-attr t 'w:pos)))
        (define at (int (x-attr t 'w:pos)))
        (define left (filter (lambda (s) (not (= (first s) at))) stops))
        (case (x-attr t 'w:val "left")
          [("clear") left]
          [else (cons (list at (case (x-attr t 'w:val "left") [("center") "center"] [("right" "end") "right"] [("decimal") "decimal"] [else "left"])
                            (case (x-attr t 'w:leader "none") [("dot" "middleDot") "dot"] [("hyphen") "hyphen"] [("underscore" "heavy") "underscore"] [else #f]))
                      left)])))
    (define of-style
      (let up ([id id] [seen '()])
        (define e (and id (not (member id seen)) (hash-ref word-styles id #f)))
        (if e (over (up (val e 'w:basedOn) (cons id seen)) (kid e 'w:pPr)) (over '() (kid (kid (kid (side-styles is) 'w:docDefaults) 'w:pPrDefault) 'w:pPr)))))
    (tab-order (over of-style ppr)))
  (define (stops->x stops)
    (x 'style:tab-stops '()
       (for/list ([s (in-list stops)])
         (define leader (assoc (third s) '(("dot" "dotted" ".") ("hyphen" "solid" "-") ("underscore" "solid" "_"))))
         (x 'style:tab-stop (append (list (cons 'style:position (as-points (/ (first s) 20)))) (case (second s) [("left") '()] [("decimal") '((style:type . "char") (style:char . "."))] [else (list (cons 'style:type (second s)))])
                                    (if leader (list (cons 'style:leader-style (second leader)) (cons 'style:leader-text (third leader))) '()))
            '()))))

  ;; Of a paragraph: its style in the file, the common one that this comes from, the common one that it is to come from, and the element of its own style, each or #f.
  (define (styles-of p)
    (define ppr (kid p 'w:pPr))
    (define own (val ppr 'odf:style))
    (define common (common-name! (val ppr 'w:pStyle)))
    (define old-common (and own (common-style st own)))
    (values own old-common (or common (and old-common (pair? (style-chain st "paragraph" "Standard")) "Standard"))
            (and own (let ([e (first* (style-chain st "paragraph" own))]) (and e (not (equal? own old-common)) e)))))
  ;; The style that its letters are to be compared with: what is said in parts of a size is another size under another style.
  (define under-memo (make-hash))
  (define (letters-under p)
    (define-values (own old-common parent base) (styles-of p))
    (cond [(equal? parent old-common) own]
          [(not base) parent]
          [else (hash-ref! under-memo (cons own parent)
                           (lambda ()
                             (define name (format "~a under ~a" own parent))
                             (set! st (styles-with st (struct-copy x base [attrs (with-attribute (with-attribute (x-attrs base) 'style:parent-style-name parent) 'style:name name)]) #f))
                             name))]))

  ;; The style of a paragraph that is written anew, or #f for none. break: 'page when it begins a page, 'none when it does not, 'any where that shows nothing.
  ;; letters: more to say of its letters, for one without any.
  (define (paragraph-style p in-list? break letters)
    (define ppr (kid p 'w:pPr))
    (define-values (own old-common parent base) (styles-of p))
    (define-values (changed break-too?) (paragraph-attributes ppr (own-paragraph-properties st own) #:indents? (not in-list?)))
    (define breaks?
      (cond [(and own (equal? parent old-common)) (page-before? st own)]
            [(and base (or (x-attr base 'style:master-page-name) (let ([q (element base 'style:paragraph-properties)]) (and q (x-attr q 'fo:break-before))))) (page-before? st own)]
            [else (and parent (page-before? st parent))]))
    (define break-change
      (case (if break-too? 'page break)
        [(page) (if breaks? '() '((fo:break-before . "page")))]
        [(none) (if breaks? '((fo:break-before . "auto")) '())]
        [else '()]))
    (define all (append changed break-change))
    (define stops (stops-now (or (val ppr 'w:pStyle) "Standard") ppr))
    (define stops-changed? (not (equal? stops (tab-stops st (if (or (equal? parent old-common) (and base (element base 'style:paragraph-properties 'style:tab-stops))) own parent)))))
    (cond
      [(and (null? all) (null? letters) (not stops-changed?) (equal? parent old-common)) own]
      [(and (null? all) (null? letters) (not stops-changed?) (not base)) parent]
      [else
       (define start (or base (x 'style:style '((style:family . "paragraph")) '())))
       (define (with-properties e name attributes)
         (define its (or (element e name) (x name '() '())))
         ;; all sides at once, said one by one
         (define sides (if (and (assq 'fo:margin (x-attrs its)) (ormap (lambda (a) (memq (car a) '(fo:margin-top fo:margin-bottom fo:margin-left fo:margin-right))) attributes))
                           (let ([m (x-attr its 'fo:margin)])
                             (for/fold ([as (without (x-attrs its) 'fo:margin)]) ([side (in-list '(fo:margin-left fo:margin-right fo:margin-top fo:margin-bottom))]) (if (assq side as) as (with-attribute as side m))))
                           (x-attrs its)))
         (define new (struct-copy x its [attrs (for/fold ([as sides]) ([a (in-list attributes)]) (with-attribute as (car a) (cdr a)))]))
         (cond [(null? attributes) e]
               [(element e name) (struct-copy x e [kids (map (lambda (k) (if (eq? k its) new k)) (x-kids e))])]
               ;; those of the paragraph come before those of its letters
               [(eq? name 'style:paragraph-properties) (struct-copy x e [kids (cons new (x-kids e))])]
               [else (struct-copy x e [kids (append (x-kids e) (list new))])]))
       (define styled (with-properties start 'style:paragraph-properties all))
       (define with-stops
         (cond [(not stops-changed?) styled]
               [else (define its (or (element styled 'style:paragraph-properties) (x 'style:paragraph-properties '() '())))
                     (with-child styled (with-child its (stops->x stops) (map x-name (x-elements its))) (map x-name (x-elements styled)))]))
       (define e (with-properties with-stops 'style:text-properties letters))
       (define attributes (with-attribute (x-attrs e) 'style:parent-style-name parent))
       (style! "P" (struct-copy x e [attrs (if (equal? break-change '((fo:break-before . "auto"))) (without attributes 'style:master-page-name) attributes)]))]))

  ;; ---- comments

  ;; author, time, words, parent (its w:id) or #f, done?
  (struct remark (author time words parent done?))
  (define (remarks s)
    (define entries (for/hash ([e (in-list (if (side-extended s) (x-elements (side-extended s)) '()))]) (values (x-attr e 'w15:paraId) e)))
    (define all (if (side-comments s) (x-kids-named (side-comments s) 'w:comment) '()))
    (define (last-id c) (let ([ps (x-kids-named c 'w:p)]) (and (pair? ps) (x-attr (last ps) 'w14:paraId))))
    (define ids (for/hash ([c (in-list all)] #:when (last-id c)) (values (last-id c) (x-attr c 'w:id))))
    (for/hash ([c (in-list all)])
      (define entry (hash-ref entries (last-id c) #f))
      (values (x-attr c 'w:id)
              (remark (x-attr c 'w:author "") (x-attr c 'w:date "") (map (lambda (p) (string-append* (map x-text (all-named p 'w:t)))) (x-kids-named c 'w:p))
                      (and entry (hash-ref ids (x-attr entry 'w15:paraIdParent) #f)) (and entry (equal? (x-attr entry 'w15:done) "1"))))))
  (define old-remarks (remarks was))
  (define new-remarks (remarks is))
  (define (remark-element id) (let ([n (int id)]) (and (hash-ref old-remarks id #f) (exact-nonnegative-integer? n) (< n (vector-length elements)) (vector-ref elements n))))
  (define remark-names (make-hash))    ; id -> office:name
  (define annotation-names (for/hash ([e (in-vector elements)] #:when (named? e 'office:annotation)) (values (x-attr e 'office:name "") #t)))
  (define (remark-name! id)
    (hash-ref! remark-names id
               (lambda ()
                 (define e (remark-element id))
                 (or (and e (x-attr e 'office:name))
                     (for*/first ([i (in-naturals (add1 (hash-count annotation-names)))] [name (in-value (format "__Annotation__~a_~a" i id))] #:unless (hash-ref annotation-names name #f)) name)))))
  (define (words->paragraphs lines) (for/list ([l (in-list (if (null? lines) '("") lines))]) (x 'text:p '() (append* (map piece-what (with-spaces (list (piece l '() #f #f #f))))))))
  (define parents-of-new (for*/hash ([(id r) (in-hash new-remarks)] #:when (and (not (remark-element id)) (remark-parent r))) (values (remark-parent r) #t)))
  (for ([(id r) (in-hash new-remarks)] #:when (remark-element id))
    (define e (remark-element id))
    (define before (hash-ref old-remarks id))
    (define e1 (if (and (hash-ref parents-of-new id #f) (not (x-attr e 'office:name))) (struct-copy x e [attrs (cons (cons 'office:name (remark-name! id)) (x-attrs e))]) e))
    (define e2 (if (eq? (and (remark-done? r) #t) (and (remark-done? before) #t)) e1 (struct-copy x e1 [attrs (with-attribute (x-attrs e1) 'loext:resolved (if (remark-done? r) "true" "false"))])))
    (define e3
      (if (equal? (remark-words r) (remark-words before))
          e2
          (struct-copy x e2 [kids (append (filter (lambda (k) (not (named? k 'text:p 'text:list))) (x-kids e2)) (words->paragraphs (remark-words r)))])))
    (unless (eq? e3 e) (hash-set! instead e e3)))
  (define (annotation id)
    (define e (remark-element id))
    (define r (hash-ref new-remarks id #f))
    (cond
      [e (kept e)]
      [(not r) (cannot "a comment has no words")]
      [else
       (x 'office:annotation (append (list (cons 'office:name (remark-name! id))) (if (remark-done? r) '((loext:resolved . "true")) '()) (if (remark-parent r) (list (cons 'loext:parent-name (remark-name! (remark-parent r)))) '()))
          (append (list (x 'dc:creator '() (list (remark-author r))) (x 'dc:date '() (list (plain-time (remark-time r))))) (words->paragraphs (remark-words r))))]))
  (define (ids-of name)
    (for/hash ([e (in-list (all-named (side-document is) name))]) (values (x-attr e 'w:id) #t)))
  (define-values (range-starts range-ends) (values (ids-of 'w:commentRangeStart) (ids-of 'w:commentRangeEnd)))
  (define (ranged? id) (and (hash-ref range-starts id #f) (hash-ref range-ends id #f)))

  ;; ---- notes

  (define (notes-of root) (for/hash ([n (in-list (if root (x-elements root) '()))]) (values (x-attr n 'w:id) n)))
  (define-values (old-notes new-notes) (values (cons (notes-of (side-footnotes was)) (notes-of (side-endnotes was))) (cons (notes-of (side-footnotes is)) (notes-of (side-endnotes is)))))
  (define note-count 0)
  (define (note-words n)
    (define outer open)
    (set! open '())
    (begin0 (blocks (x-kids n) 'note) (set! open outer)))
  ;; Those of the file whose words are others now. Their paragraphs know nothing of it.
  (define (change-notes!)
    (for* ([part (in-list (list car cdr))] [name (in-value (if (eq? part car) 'w:footnoteReference 'w:endnoteReference))]
           [reference (in-list (all-named (side-document was) name))])
      (define e (its-element reference))
      (define id (x-attr reference 'w:id))
      (define now (hash-ref (part new-notes) id #f))
      (when (and e now (not (equal? now (hash-ref (part old-notes) id #f))))
        (define body (note-words now))
        (hash-set! instead e (struct-copy x e [kids (for/list ([k (in-list (x-kids e))]) (if (named? k 'text:note-body) (struct-copy x k [kids body]) k))])))))
  (define (note reference)
    (define end? (named? reference 'w:endnoteReference))
    (define id (x-attr reference 'w:id))
    (define e (its-element reference))
    (define now (hash-ref ((if end? cdr car) new-notes) id #f))
    (cond
      [e (kept e)]
      [(not now) (cannot "a note has no words")]
      [else
       (set! note-count (add1 note-count))
       (x 'text:note (list (cons 'text:id (format "rackmac-note~a" note-count)) (cons 'text:note-class (if end? "endnote" "footnote")))
          (list (x 'text:note-citation '() (list "1")) (x 'text:note-body '() (note-words now))))]))

  ;; ---- a paragraph

  (define (person e) (list (x-attr e 'w:author "") (x-attr e 'w:date "")))
  (define bookmark-names (for/hash ([e (in-list (all-named (side-document is) 'w:bookmarkStart))]) (values (x-attr e 'w:id) (x-attr e 'w:name ""))))
  (define boxes-placed (for*/hasheq ([e (in-list (all-named (side-document is) 'w:proofErr))] [its (in-value (its-element e))] #:when its) (values its #t)))
  ;; own: the style of the paragraph, and that of what was deleted, which may have been in another one
  (define (pieces-in kids own link inserted deleted)
    (define (mark e) (list (piece e #f link inserted deleted)))
    (append*
     (for/list ([k (in-list (simple-fields kids))] #:when (x? k))
       (case (x-name k)
         [(w:pPr) '()]
         [(w:r) (run-pieces k own link inserted deleted)]
         [(w:ins w:moveTo) (pieces-in (x-kids k) own link (person k) deleted)]
         [(w:del w:moveFrom) (pieces-in (x-kids k) own link inserted (person k))]
         [(w:hyperlink) (pieces-in (x-kids k) own k inserted deleted)]
         [(w:fldSimple)
          (define its (pieces-in (x-kids k) own link inserted deleted))
          (define e (its-element k))
          (define same-field? (and e (pair? its) (equal? (x-text k) (hash-ref fields e #f))))
          (when (and same-field? (pair? (remove-duplicates (map piece-styles its))) (pair? (rest (remove-duplicates (map piece-styles its)))))
            (cannot "a field, such as a date, can only have one look for all of its words"))
          (define of-pages (and (not e) (pair? its) (page-field (x-attr k 'w:instr))))
          (cond [same-field? (list (struct-copy piece (first its) [what (kept e)]))]
                [of-pages (list (struct-copy piece (first its) [what (struct-copy x of-pages [kids (list (x-text k))])]))]
                [else its])]
         [(w:proofErr w:sdt)
          (define e (its-element k))
          (cond [(not e) (if (eq? (x-name k) 'w:sdt) (cannot "it has a part of a kind that is only in .docx files") '())]
                ;; what stood in what was deleted stays there
                [else (list (piece (kept e) #f link inserted (and deleted (in-any? e 'text:tracked-changes) deleted)))])]
         [(w:bookmarkStart) (mark (let ([e (its-element k)]) (if e (kept e) (x 'text:bookmark-start (list (cons 'text:name (x-attr k 'w:name ""))) '()))))]
         [(w:bookmarkEnd) (mark (let ([e (its-element k)]) (if e (kept e) (x 'text:bookmark-end (list (cons 'text:name (hash-ref bookmark-names (x-attr k 'w:id) ""))) '()))))]
         [(w:commentRangeStart) (if (ranged? (x-attr k 'w:id)) (mark (annotation (x-attr k 'w:id))) '())]
         [(w:commentRangeEnd)
          (define e (its-element k))
          (if (ranged? (x-attr k 'w:id)) (mark (if e (kept e) (x 'office:annotation-end (list (cons 'office:name (remark-name! (x-attr k 'w:id)))) '()))) '())]
         [else (cannot "it has a part of a kind that is only in .docx files")]))))
  (define after-number? #f)
  (define (run-pieces r own link inserted deleted)
    (define styles (letters-styles (kid r 'w:rPr) (if deleted (cdr own) (car own))))
    (define (one what) (list (piece what styles link inserted deleted)))
    (append*
     (for/list ([i (in-list (x-elements r))])
       (case (x-name i)
         [(w:rPr w:annotationRef w:lastRenderedPageBreak) '()]
         [(w:footnoteRef w:endnoteRef) (set! after-number? #t) '()]
         ;; Word puts a space between a note's number and its words, and LibreOffice does not
         [(w:t w:delText) (begin0 (one (if after-number? (regexp-replace #rx"^ " (x-text i) "") (x-text i))) (set! after-number? #f))]
         [(w:tab) (one (x 'text:tab '() '()))]
         [(w:br) (one (if (equal? (x-attr i 'w:type) "page") 'page (x 'text:line-break '() '())))]
         [(w:cr) (one (x 'text:line-break '() '()))]
         [(w:noBreakHyphen) (one "\u2011")]
         [(w:softHyphen) (one "\u00AD")]
         [(w:footnoteReference w:endnoteReference) (one (note i))]
         [(w:commentReference) (if (ranged? (x-attr i 'w:id)) '() (list (piece (annotation (x-attr i 'w:id)) #f link inserted deleted)))]
         [(w:drawing w:object w:pict)
          (define e (its-element i))
          (one (if e (changed-picture (kept e) (hash-ref drawings e #f) i) (new-picture i)))]
         [(w:fldChar w:instrText w:delInstrText) (cannot "cross-references and other fields can only be put in with LibreOffice")]
         [else (cannot "it has a part of a kind that is only in .docx files")]))))
  ;; e: the frame, as it was but for the size of its picture and what that says. before: these two as they were, or #f for what is no picture.
  (define (changed-picture e before drawing)
    (define now (and before (picture-in drawing)))
    (define-values (wide high about) (if now (apply values (rest now)) (values #f #f #f)))
    (define sized
      (if (and now wide high (not (equal? (take before 2) (list wide high))))
          (struct-copy x e [attrs (without (with-attribute (with-attribute (x-attrs e) 'svg:width (as-points (* 3/4 wide))) 'svg:height (as-points (* 3/4 high)))
                                           'style:rel-width 'style:rel-height 'fo:min-width 'fo:min-height)])
          e))
    (if (and now (not (equal? (third before) about))) (with-description sized (or about "")) sized))
  ;; A title is what shows first, so words that are there go into the one that shows; without any words there is neither.
  (define (with-description e about)
    (define (empty-one? k) (or (string=? about "") (string=? (x-text k) "")))
    (define kids (filter (lambda (k) (not (and (x? k) (memq (x-name k) '(svg:title svg:desc)) (empty-one? k)))) (x-kids e)))
    (define shown (or (findf (lambda (k) (named? k 'svg:title)) (filter x? kids)) (findf (lambda (k) (named? k 'svg:desc)) (filter x? kids))))
    (define new (x (if shown (x-name shown) 'svg:desc) '() (list about)))
    (struct-copy x e [kids (cond [(string=? about "") kids]
                                 [shown (map (lambda (k) (if (eq? k shown) new k)) kids)]
                                 ;; after what shows, and before what says where a click leads
                                 [else (let-values ([(before after) (splitf-at kids (lambda (k) (not (and (x? k) (memq (x-name k) '(draw:image-map draw:contour-polygon draw:contour-path))))))])
                                         (append before (list new) after))])]))
  (define frame-names (for/hash ([e (in-vector elements)] #:when (x-attr e 'draw:name)) (values (x-attr e 'draw:name) #t)))
  (define frame-count 0)
  (define (new-picture e)
    (define found (picture-in e))
    (define bytes (and found ((side-part is) (first found))))
    (define end (and bytes (for/first ([k (in-list '((#rx#"^\211PNG" . "png") (#rx#"^\377\330" . "jpg") (#rx#"^GIF8" . "gif") (#rx#"^BM" . "bmp")))] #:when (regexp-match? (car k) bytes)) (cdr k))))
    (unless (and end (second found) (third found)) (cannot "a drawing or a picture of this kind can only be put in with LibreOffice"))
    ;; the same picture is there once, however often it shows
    (define name (format "Pictures/~a.~a" (bytes->hex-string (sha1-bytes bytes)) end))
    (hash-set! pictures name bytes)
    (define called (let next () (set! frame-count (add1 frame-count)) (let ([n (format "Picture ~a" frame-count)]) (if (hash-ref frame-names n #f) (next) n))))
    (define look (style! "fr" (style-element "graphic" "" (list (x 'style:graphic-properties '((style:vertical-pos . "top") (style:vertical-rel . "baseline")) '())))))
    (define about (fourth found))
    (x 'draw:frame (list (cons 'draw:style-name look) (cons 'draw:name called) '(text:anchor-type . "as-char")
                         (cons 'svg:width (as-points (* 3/4 (second found)))) (cons 'svg:height (as-points (* 3/4 (third found)))) '(draw:z-index . "0"))
       (append (list (x 'draw:image (list (cons 'xlink:href name) '(xlink:type . "simple") '(xlink:show . "embed") '(xlink:actuate . "onLoad")) '()))
               (if (and about (not (string=? about ""))) (list (x 'svg:desc '() (list about))) '()))))
  (define (link->x link inside)
    (define e (its-element link))
    (define to (link-target is link))
    (cond [(not e) (x 'text:a (list '(xlink:type . "simple") (cons 'xlink:href to)) inside)]
          [(equal? to (hash-ref links e #f)) (x 'text:a (x-attrs e) inside)]
          [else (x 'text:a (with-attribute (x-attrs e) 'xlink:href to) inside)]))

  ;; The region for these paragraphs that were deleted in p: the one that says so already, if there is one.
  (define (deletion! person paragraphs p)
    (define e (its-element p))
    ;; the last of them is a part of p, and so is its style p's
    (define (plain all)
      (for/list ([k (in-list all)] [left (in-range (length all) 0 -1)]) (struct-copy x (finished k) [attrs (if (= left 1) (without (x-attrs k) 'text:style-name) (x-attrs k))])))
    (define wanted (plain paragraphs))
    (or (for/or ([mark (in-list (if e (all-named e 'text:change) '()))])
          (define id (x-attr mark 'text:change-id ""))
          (define its (element (hash-ref regions id #f) 'text:deletion))
          (and its (not (hash-ref used-regions id #f)) (same-person? person (region-person (hash-ref regions id)))
               (equal? wanted (plain (filter (lambda (k) (not (named? k 'office:change-info))) (x-elements its))))
               (begin (hash-set! used-regions id #t) id)))
        (new-region! 'text:deletion person paragraphs)))

  ;; What is in one paragraph, of w:p's that go together: the pieces that are not deleted, with a mark for each stretch that is.
  (define (flow lines)
    (define (break-of p name) (let ([e (kid (kid (kid p 'w:pPr) 'w:rPr) name)]) (and e (person e))))
    (define last-line (last lines))
    ;; the breaks between them as pieces too
    (define all
      (append* (for/list ([p (in-list lines)] [left (in-range (length lines) 0 -1)])
                 (append (pieces-in (x-kids p) (cons (letters-under last-line) (letters-under p)) #f #f #f) (if (> left 1) (list (piece 'break '() #f (break-of p 'w:ins) (or (break-of p 'w:del) '("" "")))) '())))))
    (define (marks ms) (map (lambda (m) (piece m #f #f #f #f)) ms))
    (define out
      (let loop ([all all] [lines lines] [out '()])
        (cond
          [(null? all) out]
          [(and (piece-deleted (first all)) (not (eq? (piece-what (first all)) 'page)))
           (define one (first all))
           (define (same? p) (and (piece-deleted p) (same-person? (piece-deleted p) (piece-deleted one)) (same-person? (piece-inserted p) (piece-inserted one)) (not (eq? (piece-what p) 'page))))
           (define-values (gone others) (splitf-at all same?))
           (define switched (marks (switch! (piece-inserted one))))
           (define id (deletion! (piece-deleted one) (deleted-paragraphs gone lines) (last lines)))
           ;; what goes over the end of a paragraph has its mark in none of the links
           (define change (piece (change-mark 'text:change id) #f (and (not (ormap (lambda (p) (eq? (piece-what p) 'break)) gone)) (piece-link one)) #f #f))
           (loop others (list-tail lines (count (lambda (p) (eq? (piece-what p) 'break)) gone)) (cons change (append (reverse switched) out)))]
          [(mark? (first all)) (loop (rest all) lines (cons (first all) out))]
          [else (loop (rest all) lines (cons (first all) (append (reverse (marks (switch! (piece-inserted (first all))))) out)))])))
    (reverse (append (reverse (marks (switch! (break-of last-line 'w:ins)))) out)))
  ;; lines: those that the pieces are in, from the first piece's on
  (define (deleted-paragraphs gone lines)
    (let loop ([gone gone] [lines lines])
      (define-values (its others) (splitf-at gone (lambda (p) (not (eq? (piece-what p) 'break)))))
      (define made (paragraph-element (first lines) #f (paragraph-style (first lines) #t 'any '()) (nested (with-spaces its) link->x)))
      (if (null? others) (list made) (cons made (loop (rest others) (rest lines))))))

  ;; A text:h or a text:p. e: the element that it is, or #f for a new one.
  (define (paragraph-element p e style kids)
    (define ppr (kid p 'w:pPr))
    (define said (int (val ppr 'w:outlineLvl)))
    (define level (cond [(not said) (style-level (val ppr 'w:pStyle))] [(<= 0 said 5) (add1 said)] [else #f]))
    (define old (and e (named? e 'text:h) (max 1 (or (int (x-attr e 'text:outline-level)) 1))))
    (define attributes (without (if e (x-attrs e) '()) 'text:style-name 'text:outline-level 'text:is-list-header))
    (define header? (and level (equal? (val (kid ppr 'w:numPr) 'w:numId) "0")))
    (x (if level 'text:h 'text:p)
       (append (if style (list (cons 'text:style-name style)) '())
               (if level (list (cons 'text:outline-level (digits (if (and old (= (min 6 old) level)) old level)))) '())
               (if header? '((text:is-list-header . "true")) '())
               (if level attributes (without attributes 'text:restart-numbering 'text:start-value)))
       kids))

  (define begun? #f)                   ; as in as-word.rkt
  (define break-next? #f)              ; whether a page break came last, which here is said of the paragraph after it
  ;; -> the elements for one paragraph: more than one where there are pages' breaks in it
  (define (paragraph lines where in-list?)
    (define p (last lines))
    (define e (let ([e (its-element p)]) (and e (equal? (x-attr p 'w14:paraId) (paragraph-id (hash-ref numbers e))) e)))
    (define first? (and (eq? where 'body) (not begun?)))
    (define body? (eq? where 'body))
    (define break-first? (and body? break-next?))
    (when body? (set! begun? #t) (set! break-next? #f))
    (define (page? q) (eq? (piece-what q) 'page))
    (define begins-page?
      (let ([r (findf (lambda (k) (named? k 'w:r 'w:ins 'w:del 'w:hyperlink)) (x-kids (first lines)))])
        (and r (named? r 'w:r) (let ([i (findf (lambda (i) (not (named? i 'w:rPr))) (x-elements r))]) (and i (named? i 'w:br) (equal? (x-attr i 'w:type) "page"))))))
    (cond
      [(and e (not break-first?) (equal? lines (hash-ref texts e #f)) (can-stay? e)
            (or (not (eq? where 'body)) (if first? (not begins-page?) (eq? (and begins-page? #t) (and (page-before? st (x-attr e 'text:style-name)) #t)))))
       (list (stay! e))]
      [else
       (define all (flow lines))
       (define-values (before after) (splitf-at all (lambda (q) (not (page? q)))))
       (define (split l) (define-values (a b) (splitf-at l (lambda (q) (not (page? q))))) (if (null? b) (list a) (cons a (split (rest b)))))
       (when (and (pair? after) (not (eq? where 'body))) (cannot "a table or a note cannot have a page break in it"))
       ;; One without words is what Word puts before a new page, unless it stands in the file.
       (define only? (and (pair? after) (andmap mark? before) (andmap mark? (rest after))))
       (define leading? (and (pair? after) (andmap mark? before) (or e (not only?))))
       (define split-up (if leading? (let ([l (split (rest after))]) (cons (append before (first l)) (rest l))) (split all)))
       (define trailing? (and (pair? (rest split-up)) (andmap mark? (last split-up))))
       (define parts (if trailing? (let ([l (drop-right split-up 1)]) (append (drop-right l 1) (list (append (last l) (last split-up))))) split-up))
       (when trailing? (set! break-next? #t))
       (when (pair? (rest parts)) (cannot "a page break has to stand at the beginning of a paragraph or at its end"))
       (define made
         (for/list ([its (in-list parts)] [i (in-naturals)])
           (define break (cond [(or (> i 0) leading? break-first?) 'page] [(or first? (not (eq? where 'body))) 'any] [else 'none]))
           (define mark-rpr (kid (kid p 'w:pPr) 'w:rPr))
           (define letters (if (and (andmap mark? its) mark-rpr) (changed-letters mark-rpr (letters-under p) '()) '()))
           (paragraph-element p (and (= i 0) e) (paragraph-style p in-list? break letters) (nested (with-spaces its) link->x))))
       ;; nothing shows of a page break before the first paragraph, so the page before it gets one
       (if (and first? leading?) (cons (x 'text:p '() '()) made) made)]))

  ;; ---- lists

  (define nums (for/hash ([n (in-list (if (side-numbering is) (x-kids-named (side-numbering is) 'w:num) '()))]) (values (x-attr n 'w:numId) n)))
  (define abstracts (for/hash ([n (in-list (if (side-numbering is) (x-kids-named (side-numbering is) 'w:abstractNum) '()))]) (values (x-attr n 'w:abstractNumId) n)))
  (define (abstract-of num) (hash-ref abstracts (val num 'w:abstractNumId) #f))
  (define (abstract-level num level) (let ([a (abstract-of num)]) (and a (for/first ([l (in-list (x-kids-named a 'w:lvl))] #:when (equal? (x-attr l 'w:ilvl) (digits level))) l))))
  (define (outline? id) (let ([n (hash-ref nums id #f)]) (and n (equal? (x-attr n 'odf:list) "outline"))))
  (define list-styles (make-hash))
  (define (list-style! num)
    (define a (abstract-of num))
    (unless a (cannot "a list has no definition"))
    (or (x-attr a 'odf:style)
        (hash-ref! list-styles (x-attr a 'w:abstractNumId)
                   (lambda ()
                     (define name (new-name "L"))
                     (set! new-styles (cons (x 'text:list-style (list (cons 'style:name name)) (map level-style (x-kids-named a 'w:lvl))) new-styles))
                     name))))
  (define (level-style l)
    (define level (cons 'text:level (digits (add1 (or (int (x-attr l 'w:ilvl)) 0)))))
    (define ind (kid (kid l 'w:pPr) 'w:ind))
    (define-values (in hanging) (values (or (int (x-attr* ind 'w:left)) 0) (or (int (x-attr* ind 'w:hanging)) 0)))
    (define stands
      (x 'style:list-level-properties '((text:list-level-position-and-space-mode . "label-alignment"))
         (list (x 'style:list-level-label-alignment
                  (list '(text:label-followed-by . "listtab") (cons 'text:list-tab-stop-position (as-points (/ in 20))) (cons 'fo:text-indent (as-points (/ (- hanging) 20))) (cons 'fo:margin-left (as-points (/ in 20)))) '()))))
    (define shape (or (val l 'w:lvlText) ""))
    (define format (val l 'w:numFmt))
    (cond
      [(equal? format "bullet")
       (define c (if (string=? shape "") #\u2022 (string-ref shape 0)))
       (x 'text:list-level-style-bullet (list level (cons 'text:bullet-char (string (case (char->integer c) [(#xF0B7) #\u2022] [(#xF0A7) #\u25AA] [else (if (memq (char-general-category c) '(co cn cc)) #\u2022 c)]))))
          (list stands))]
      [else
       (define m (regexp-match #rx"^([^%]*)(.*%[1-9])?([^%]*)$" shape))
       (define shown (length (regexp-match* #rx"%[1-9]" shape)))
       (x 'text:list-level-style-number
          (append (list level (cons 'style:num-prefix (if m (second m) "")) (cons 'style:num-suffix (if m (fourth m) "."))
                        (cons 'style:num-format (case format [("lowerRoman") "i"] [("upperRoman") "I"] [("lowerLetter") "a"] [("upperLetter") "A"] [("none") ""] [else "1"])))
                  (if (> shown 1) (list (cons 'text:display-levels (digits shown))) '()))
          (list stands))]))
  (define nums-used (make-hash))
  ;; The number that the first item of a list is given, or #f.
  (define (start-of! id level)
    (define num (hash-ref nums id #f))
    (cond
      [(or (not num) (hash-ref nums-used (cons id level) #f)) #f]
      [else
       (hash-set! nums-used (cons id level) #t)
       (define given (for/or ([o (in-list (x-kids-named num 'w:lvlOverride))]) (and (equal? (x-attr o 'w:ilvl) (digits level)) (val o 'w:startOverride))))
       (cond [(and given (x-attr num 'odf:start)) => values]
             [(x-attr num 'odf:list) #f]
             [else (and given (not (equal? given (or (val (abstract-level num level) 'w:start) "1"))) given)])]))

  (define used (make-hasheq))          ; the lists and items of the file that are written already
  (define first-frames (make-hash))    ; key of an outermost list -> its first frame
  (define list-ids 0)
  (define (list-id! f)
    (or (cdr (or (assq 'xml:id (frame-attributes f)) '(#f . #f)))
        (let ([id (begin (set! list-ids (add1 list-ids)) (format "rackmac-list~a" list-ids))])
          (set-frame-attributes! f (with-attribute (frame-attributes f) 'xml:id id))
          id)))

  ;; ---- blocks

  (define (blocks kids where)
    (define out '())                   ; the last first
    (define levels '())                ; (mcons list item or #f), the outermost first: those that are open
    (define (level-at d) (and (< d (length levels)) (list-ref levels d)))
    (define (close-to! d) (when (> (length levels) d) (set! levels (take levels d))))
    (define (put! es) (close-to! 0) (set! out (append (reverse es) out)))
    (define (unused? want) (and (x? want) (not (hash-ref used want #f))))
    (define (open-list! d want num)
      (define now (level-at d))
      (cond
        [(and now (or (eq? (frame-key (mcar now)) want) (equal? (frame-key (mcar now)) want))) (void)]
        [(and now (> d 0) (not (unused? want))) (void)]
        [else
         (close-to! d)
         (define before (and (= d 0) (hash-ref first-frames want #f)))
         (define attributes
           (cond [(unused? want) (x-attrs want)]
                 [before (append (filter (lambda (a) (eq? (car a) 'text:style-name)) (frame-attributes before)) (list (cons 'text:continue-list (list-id! before))))]
                 [(= d 0) (list (cons 'text:style-name (list-style! num)))]
                 [else '()]))
         (when (x? want) (hash-set! used want #t))
         (define new (frame 'text:list attributes want '() #f))
         (when (and (= d 0) (not before)) (hash-set! first-frames want new))
         (if (= d 0) (set! out (cons new out)) (add! (mcdr (level-at (sub1 d))) new))
         (set! levels (append levels (list (mcons new #f))))]))
    (define (new-item! d tag attributes key)
      (close-to! (add1 d))
      (define new (frame tag attributes key '() #f))
      (when (x? key) (hash-set! used key #t))
      (add! (mcar (level-at d)) new)
      (set-mcdr! (level-at d) new)
      new)
    ;; an item that is only there for a list in it
    (define (open-item! d want)
      (define now (mcdr (level-at d)))
      (cond [(and now (eq? (frame-key now) want)) (void)]
            [(unused? want) (new-item! d (x-name want) (x-attrs want) want)]
            [now (void)]
            [else (new-item! d 'text:list-item '() #f)]))
    (define (open-path! path num)      ; all but its item
      (define depth (quotient (length path) 2))
      (for ([d (in-range depth)])
        (open-list! d (list-ref path (* 2 d)) num)
        (when (< d (sub1 depth)) (open-item! d (list-ref path (add1 (* 2 d))))))
      (sub1 depth))
    (define (start-item! item id level es)
      (define num (hash-ref nums id #f))
      (define path (and item (list-path item)))
      (define its-own? (and path (hash-ref seen-lists (cons (first path) id) #f)))
      (define same-place? (and its-own? (= level (min 8 (sub1 (quotient (length path) 2))))))
      (define list-number (and num (int (x-attr num 'odf:list))))
      (define outer (cond [its-own? (first path)] [list-number (vector-ref elements list-number)] [else (string-append "num " id)]))
      (define d (open-path! (if same-place? path (cons outer (make-list (add1 (* 2 level)) #f))) num))
      (define now (mcdr (level-at d)))
      (define start (start-of! id level))
      (define its
        (cond [(and now item (eq? (frame-key now) item) (not (frame-words? now))) (close-to! (add1 d)) now]
              [else (new-item! d 'text:list-item (without (if (and same-place? (unused? item)) (x-attrs item) '()) 'text:start-value) item)]))
      (when start (set-frame-attributes! its (with-attribute (frame-attributes its) 'text:start-value start)))
      (set-frame-words?! its #t)
      (for ([e (in-list es)]) (add! its e)))
    (define (within-item! item words? es)
      (define at (for/first ([l (in-list levels)] [d (in-naturals)] #:when (and (mcdr l) (eq? (frame-key (mcdr l)) item))) d))
      (define its
        (cond [at (close-to! (add1 at)) (mcdr (level-at at))]
              [else
               (define d (open-path! (list-path item) #f))
               (define whole? (and (unused? item) (or (not words?) (named? item 'text:list-header))))
               (new-item! d (if whole? (x-name item) 'text:list-header) (if whole? (x-attrs item) '()) item)]))
      (when words? (set-frame-words?! its #t))
      (for ([e (in-list es)]) (add! its e)))
    (define (put-by-item! e es) (define item (its-element e 'odf:item)) (if item (within-item! item #f es) (put! es)))
    ;; the marks that are to stand between blocks before this element, for what is open to be what it was there
    (define (synced e)
      (define want (hash-ref open-before e '()))
      (cond [(equal? open want) '()]
            [else (define ends (map (lambda (id) (change-mark 'text:change-end id)) open))
                  (set! open '())
                  (define free (filter (lambda (id) (not (hash-ref used-regions id #f))) want))
                  (for ([id (in-list free)]) (hash-set! used-regions id #t))
                  (set! open free)
                  (append ends (map (lambda (id) (change-mark 'text:change-start id)) (reverse free)))]))
    (let loop ([items (grouped kids)])
      (unless (null? items)
        (define i (first items))
        (define others
          (cond
            [(list? i)
             ;; where it stands: as the last of them, whose end is not deleted, says; what goes on from an item of the file is one with it
             (define p (let ([its (its-element* (last i) 'odf:within)]) (if (and its (eq? its (its-element* (first i) 'odf:item))) (first i) (last i))))
             (when (ormap (lambda (p) (kid (kid p 'w:pPr) 'w:sectPr)) i) (cannot "sections can only be changed in LibreOffice"))
             (define-values (id level) (number-of p))
             (define within (its-element* p 'odf:within))
             (define list? (and id (not (outline? id))))
             (define es (paragraph i where (or list? (and within #t))))
             (cond [list? (start-item! (its-element* p 'odf:item) id level es)]
                   [within (within-item! within #t es)]
                   [else (put! es)])
             (rest items)]
            [(named? i 'w:tbl) (put-by-item! i (list (table i where))) (rest items)]
            [(named? i 'w:sectPr 'w:bookmarkStart 'w:bookmarkEnd) (rest items)]
            [(and (named? i 'w:sdt) (x-attr i 'odf:box))
             (define box (its-element i 'odf:box))
             ;; one whose paragraph is gone stands in one of its own
             (unless (hash-ref boxes-placed box #f) (put! (list (x 'text:p '() (list (kept box))))))
             (rest items)]
            [(and (named? i 'w:sdt 'w:proofErr) (its-element i)) =>
             (lambda (e)
               (cond
                 [(equal? (x-attr i 'odf:edge) "start")
                  (define-values (inside after) (splitf-at (rest items) (lambda (k) (not (and (x? k) (equal? (x-attr k 'odf:edge) "end") (eq? (its-element k) e))))))
                  (define its (struct-copy x e [kids (blocks* inside where)]))
                  (put-by-item! i (list its))
                  (if (pair? after) (rest after) '())]
                 [(eq? e change-list) (rest items)]
                 [(named? e 'text:change-start 'text:change-end)
                  (define id (x-attr e 'text:change-id ""))
                  (cond [(not (insertion? id)) (put-by-item! i (list e))]
                        [(can-stay-mark? e id) (put-by-item! i (list e)) (hash-set! used-regions id #t) (set! open (hash-ref open-after e))])
                  (rest items)]
                 [else (when (eq? (x-name i) 'w:sdt) (when (eq? where 'body) (set! begun? #t)))
                       (define marks (synced e))
                       (put-by-item! i (append marks (list (stay! e))))
                       (rest items)]))]
            [(named? i 'w:sdt) (cannot "a table of contents can only be put in with LibreOffice")]
            [(named? i 'w:proofErr) (rest items)]
            [else (cannot "it has a part of a kind that is only in .docx files")]))
        (loop others)))
    (reverse out))
  (define (can-stay-mark? e id) (and (equal? open (hash-ref open-before e '())) (or (named? e 'text:change-end) (not (hash-ref used-regions id #f)))))
  (define (blocks* items where) (blocks (append* (map (lambda (i) (if (list? i) i (list i))) items)) where))

  ;; ---- tables

  (define (table t where)
    (define e (its-element t))
    (when (eq? where 'body)
      (when break-next? (cannot "a page break needs a paragraph after it"))
      (set! begun? #t))
    (define old (and e (hash-ref tables e #f)))
    (define (shape t)                  ; all but what is in the cells
      (for/list ([k (in-list (x-kids t))])
        (if (named? k 'w:tr) (struct-copy x k [kids (map (lambda (c) (if (named? c 'w:tc) (x 'w:tc (x-attrs c) (x-kids-named c 'w:tcPr)) c)) (x-kids k))]) k)))
    (cond
      [(and old (equal? t old) (can-stay? e)) (stay! e)]
      [(and old (equal? (shape t) (shape old)))
       (define new (make-hasheq))
       (define more (make-hasheq))     ; a row that has fewer cells than others -> those it gets, since there are words in them
       (for ([r (in-list (x-kids-named t 'w:tr))])
         (define-values (there missing) (partition its-element (x-kids-named r 'w:tc)))
         (for ([c (in-list there)]) (hash-set! new (its-element c) (cell-content c (its-element c))))
         (define filled (dropf-right missing (lambda (c) (andmap (lambda (k) (string=? (x-text k) "")) (filter (lambda (k) (not (named? k 'w:tcPr))) (x-kids c))))))
         (when (and (pair? filled) (its-element r)) (hash-set! more (its-element r) (append-map missing-cell filled))))
       (let put ([e e])
         (cond [(hash-ref new e #f) => values]
               [else (struct-copy x e [kids (append (map (lambda (k) (if (x? k) (put k) k)) (x-kids e)) (hash-ref more e '()))])]))]
      [else (new-table t e old)]))
  ;; A cell that the file does not have -> the elements for the places it takes.
  (define (missing-cell c)
    (define properties (kid c 'w:tcPr))
    (define covered (x 'table:covered-table-cell '() '()))
    (define wide (max 1 (or (int (val properties 'w:gridSpan)) 1)))
    (if (kid properties 'w:vMerge)
        (make-list wide covered)
        (cons (x 'table:table-cell '() (blocks (filter (lambda (k) (not (named? k 'w:tcPr))) (x-kids c)) 'cell)) (make-list (sub1 wide) covered))))
  ;; The cell with what is in it now.
  (define (cell-content c its)
    (if (and (equal? c (hash-ref cells its #f)) (can-stay? its))
        (stay! its)
        (struct-copy x its [kids (blocks (filter (lambda (k) (not (named? k 'w:tcPr))) (x-kids c)) 'cell)])))
  (define (new-table t e old)
    (define rows (x-kids-named t 'w:tr))
    (for ([r (in-list rows)])
      (define properties (kid r 'w:trPr))
      (when (or (kid properties 'w:ins) (kid properties 'w:del) (ormap (lambda (c) (or (kid (kid c 'w:tcPr) 'w:cellIns) (kid (kid c 'w:tcPr) 'w:cellDel))) (x-kids-named r 'w:tc)))
        (cannot "rows and columns cannot be tracked as changes there. Turn off Track Changes, and then add or remove them")))
    (define (widths-of t) (map (lambda (g) (int (x-attr g 'w:w))) (x-kids-named (kid t 'w:tblGrid) 'w:gridCol)))
    (define widths (widths-of t))
    (define known? (andmap (lambda (w) (and w (positive? w))) widths))
    (define total (and known? (apply + widths)))
    ;; ---- columns
    (define old-columns               ; width -> the style of a column that wide
      (if e
          (for/fold ([h (hash)]) ([w (in-list (widths-of old))] [c (in-list (columns-in e))]) (if (and w (x-attr c 'table:style-name)) (hash-set h w (x-attrs c)) h))
          (hash)))
    (define columns
      (for/list ([w (in-list widths)])
        (x 'table:table-column
           (cond [(hash-ref old-columns w #f) => (lambda (as) (without as 'table:number-columns-repeated 'xml:id))]
                 [known? (list (cons 'table:style-name (style! "Column" (style-element "table-column" "" (list (x 'style:table-column-properties (list (cons 'style:column-width (from-twips (digits w)))) '()))))))]
                 [else '()])
           '())))
    ;; ---- cells
    (define lined? (and (not e) (kid (kid t 'w:tblPr) 'w:tblBorders) #t))
    (define count (max 1 (length widths)))
    (define (int-of e name usual) (or (int (val e name)) usual))
    (define placed                     ; for each row: (list column span merge cell)
      (for/list ([r (in-list rows)])
        (define-values (made _next)
          (for/fold ([made '()] [column 0]) ([c (in-list (x-kids-named r 'w:tc))])
            (define properties (kid c 'w:tcPr))
            (define span (max 1 (int-of properties 'w:gridSpan 1)))
            (define merge (kid properties 'w:vMerge))
            (values (cons (list column span (and merge (if (equal? (x-attr merge 'w:val) "restart") 'restart 'continue)) c) made) (+ column span))))
        (reverse made)))
    (define styles (make-vector (+ count 1) #f))      ; of each column's cells, for new ones
    (define (note-style! p) (let ([its (its-element (fourth p))]) (when (and its (< (first p) count) (x-attr its 'table:style-name)) (vector-set! styles (first p) (x-attr its 'table:style-name)))))
    (for ([r (in-list (reverse placed))]) (for-each note-style! r))
    (define made-rows
      (for/list ([r (in-list rows)] [cells (in-list placed)] [n (in-naturals)])
        (for-each note-style! cells)
        (define its-row (its-element r))
        (x 'table:table-row (if its-row (without (x-attrs its-row) 'table:number-rows-repeated 'xml:id) '())
           (append*
            (for/list ([p (in-list cells)])
              (define-values (column span merge c) (apply values p))
              (define its (its-element c))
              (define high
                (if (eq? merge 'restart)
                    (add1 (length (takef (list-tail placed (add1 n)) (lambda (below) (let ([q (assv column below)]) (and q (eq? (third q) 'continue) (= (second q) span)))))))
                    1))
              (define style
                (cond [lined? (style! "Cell" (style-element "table-cell" "" (list (x 'style:table-cell-properties (lines-round (= n 0) (= (+ column span) count)) '()))))]
                      [else (vector-ref styles (min column count))]))
              (define attributes
                (append (without (if its (x-attrs its) (if style (list (cons 'table:style-name style)) '())) 'table:number-columns-spanned 'table:number-rows-spanned 'table:number-columns-repeated 'xml:id)
                        (if (or (> span 1) (> high 1)) (list (cons 'table:number-columns-spanned (digits span)) (cons 'table:number-rows-spanned (digits high))) '())))
              (define covered (x 'table:covered-table-cell '() '()))
              (cons (if (eq? merge 'continue) covered (x 'table:table-cell attributes (if its (x-kids (cell-content c its)) (blocks (filter (lambda (k) (not (named? k 'w:tcPr))) (x-kids c)) 'cell))))
                    (make-list (sub1 span) covered)))))))
    (define heads (length (takef rows (lambda (r) (kid (kid r 'w:trPr) 'w:tblHeader)))))
    (define-values (head-rows other-rows) (split-at made-rows heads))
    (define style
      (cond
        [(not total) (and e (x-attr e 'table:style-name))]
        [(and e (equal? (widths-of old) widths)) (x-attr e 'table:style-name)]
        [else
         (define base (and e (first* (style-chain st "table" (x-attr e 'table:style-name)))))
         (define start (or base (style-element "table" "" (list (x 'style:table-properties '((table:align . "left")) '())))))
         (define old-total (and e (let ([w (widths-of old)]) (and (andmap values w) (apply + w)))))
         (if (and base (equal? total old-total))
             (x-attr e 'table:style-name)
             (style! "Table" (struct-copy x start [kids (for/list ([k (in-list (x-kids start))])
                                                         (if (named? k 'style:table-properties)
                                                             (struct-copy x k [attrs (with-attribute (without (x-attrs k) 'style:rel-width) 'style:width (from-twips (digits total)))])
                                                             k))])))]))
    (define not-shown (if e (filter (lambda (k) (not (named? k 'table:table-column 'table:table-columns 'table:table-header-columns 'table:table-column-group 'table:table-row 'table:table-rows 'table:table-header-rows
                                                             'table:table-row-group 'text:soft-page-break)))
                                    (x-elements e))
                            '()))
    (x 'table:table (if e (with-attribute (x-attrs e) 'table:style-name style) (append (list (cons 'table:name (table-name!))) (if style (list (cons 'table:style-name style)) '())))
       (append not-shown columns (if (null? head-rows) '() (list (x 'table:table-header-rows '() head-rows))) other-rows)))
  (define (lines-round top? right?)
    (define line "0.5pt solid #000000")
    (append '((fo:padding . "0.1cm")) (list (cons 'fo:border-left line) (cons 'fo:border-right (if right? line "none")) (cons 'fo:border-top (if top? line "none")) (cons 'fo:border-bottom line))))
  (define (columns-in e)
    (append* (for/list ([k (in-list (x-elements e))])
               (case (x-name k)
                 [(table:table-column) (make-list (min 200 (max 1 (or (int (x-attr k 'table:number-columns-repeated)) 1))) k)]
                 [(table:table-header-columns table:table-columns table:table-column-group) (columns-in k)]
                 [else '()]))))
  (define table-names (make-hash (for/list ([e (in-vector elements)] #:when (named? e 'table:table)) (cons (x-attr e 'table:name "") #t))))
  (define (table-name!)
    (define name (for/first ([i (in-naturals 1)] #:unless (hash-ref table-names (format "Table~a" i) #f)) (format "Table~a" i)))
    (hash-set! table-names name #t)
    name)

  ;; ---- all of it

  (change-notes!)
  (define made (map finished (blocks (x-kids (kid (side-document is) 'w:body)) 'body)))
  (when break-next? (cannot "a page break needs a paragraph after it"))
  (define closing (switch! #f))
  (define tracking? (and (kid (side-settings is) 'w:trackRevisions) #t))
  (define was-tracking? (and (kid (side-settings was) 'w:trackRevisions) #t))
  (define referred (make-hash))
  (let look ([es (append made closing)])
    (for ([e (in-list es)] #:when (x? e))
      (when (memq (x-name e) '(text:change text:change-start text:change-end)) (hash-set! referred (x-attr e 'text:change-id "") #t))
      (look (x-kids e))))
  ;; a deleted part can have marks in it of others
  (define old-regions (filter (lambda (r) (or (hash-ref referred (region-id r) #f) (hash-ref used-regions (region-id r) #f))) (if change-list (x-elements change-list) '())))
  (define all-regions (append (map kept old-regions) (map finished (filter (lambda (r) (hash-ref referred (region-id r) #f)) (reverse new-regions)))))
  (define new-changes
    (cond [(and (eq? tracking? was-tracking?) change-list (equal? all-regions (x-elements change-list))) (list change-list)]
          [(and (null? all-regions) (not tracking?)) '()]
          [else (list (x 'text:tracked-changes
                         (let ([as (if change-list (x-attrs change-list) '())])
                           (cond [(and change-list (eq? tracking? was-tracking?)) as] [tracking? (without as 'text:track-changes)] [else (with-attribute as 'text:track-changes "false")]))
                         all-regions))]))
  (define new-text
    (let-values ([(forms others) (splitf-at made (lambda (e) (named? e 'office:forms)))])
      (struct-copy x text [kids (append forms new-changes others closing)])))
  (define new-body (let ([body (element root 'office:body)]) (struct-copy x body [kids (map (lambda (k) (if (eq? k text) new-text k)) (x-kids body))])))
  (define new-root
    (with-more (with-more (struct-copy x root [kids (map (lambda (k) (if (named? k 'office:body) new-body k)) (x-kids root))])
                          'office:font-face-decls (reverse new-faces) '(office:automatic-styles office:body))
               'office:automatic-styles (map finished (reverse new-styles)) '(office:body)))
  (values new-root (reverse new-common)))

(define (first* l) (and (pair? l) (first l)))

;; ---- the file ---------------------------------------------------------------------------------------

(define spaces
  (let ([oasis (lambda (name) (string-append "urn:oasis:names:tc:opendocument:xmlns:" name ":1.0"))])
    (hash "office" (oasis "office") "text" (oasis "text") "table" (oasis "table") "style" (oasis "style") "draw" (oasis "drawing") "fo" (oasis "xsl-fo-compatible") "svg" (oasis "svg-compatible")
          "xlink" "http://www.w3.org/1999/xlink" "dc" "http://purl.org/dc/elements/1.1/" "loext" "urn:org:documentfoundation:names:experimental:office:xmlns:loext:1.0")))
(define (with-spaces-declared root)
  (define missing (make-hash))
  (define declared (for/hash ([a (in-list (x-attrs root))]) (values (symbol->string (car a)) #t)))
  (define (note! name) (let ([m (regexp-match #rx"^([^:]+):" (symbol->string name))]) (when (and m (hash-ref spaces (second m) #f) (not (hash-ref declared (string-append "xmlns:" (second m)) #f))) (hash-set! missing (second m) #t))))
  (let look ([e root]) (note! (x-name e)) (for ([a (in-list (x-attrs e))]) (note! (car a))) (for ([k (in-list (x-kids e))] #:when (x? k)) (look k)))
  (struct-copy x root [attrs (append (for/list ([p (in-list (sort (hash-keys missing) string<?))]) (cons (string->symbol (string-append "xmlns:" p)) (hash-ref spaces p))) (x-attrs root))]))

(define most (* 1024 1024 1024))
;; content, styles: the outermost elements, or #f where the part stays. pictures: name -> bytes, for those that are new.
(define (packed f content styles pictures)
  (define (xml root) (xdoc->bytes (xdoc 'utf-8 "version=\"1.0\" encoding=\"UTF-8\"" "\n" '() (with-spaces-declared root) '())))
  (define names (office-part-names f))
  (define new (append (if content (list (cons "content.xml" (xml content))) '()) (if styles (list (cons "styles.xml" (xml styles))) '())
                      (for/list ([name (in-list (sort (hash-keys pictures) string<?))]) (cons name (hash-ref pictures name)))))
  (define (thumbnail? name) (string-prefix? name "Thumbnails/"))      ; a picture of the first page as it was
  (define type (office-part f "mimetype" 200))
  (define kept (filter (lambda (n) (not (or (member n '("mimetype" "META-INF/manifest.xml")) (thumbnail? n) (string-suffix? n "/")))) names))
  (define others                       ; the parts but for the list of them, which LibreOffice does not open a file without
    (for/list ([name (in-list (append kept (filter (lambda (n) (not (member n kept))) (map car new))))])
      (cons name (cond [(assoc name new) => cdr]
                       [else (or (office-part f name most) (cannot (string-append "its part " name " cannot be read")))]))))
  (define manifest (whole-manifest (office-tree f "META-INF/manifest.xml" (* 16 1024 1024)) (if type (bytes->string/latin-1 type) "application/vnd.oasis.opendocument.text") (map car others) thumbnail?))
  (define parts (append others (list (cons "META-INF/manifest.xml" (xdoc->bytes (xdoc 'utf-8 "version=\"1.0\" encoding=\"UTF-8\"" "\n" '() manifest '()))))))
  (odf-bytes 'text parts #:type type))

;; The list of a package's parts with all of these in it, made when the file has none. gone?: names that are not to be in it.
(define (whole-manifest old type names gone?)
  (define (path e) (x-attr e 'manifest:full-path ""))
  (define (entry name media) (x 'manifest:file-entry (list (cons 'manifest:full-path name) (cons 'manifest:media-type media)) '()))
  (define root (or old (x 'manifest:manifest '((xmlns:manifest . "urn:oasis:names:tc:opendocument:xmlns:manifest:1.0") (manifest:version . "1.3")) '())))
  (define left (filter (lambda (k) (not (and (x? k) (gone? (path k))))) (x-kids root)))
  (define listed (for/hash ([k (in-list left)] #:when (x? k)) (values (path k) #t)))
  (struct-copy x root
               [kids (append (if (hash-ref listed "/" #f) '() (list (entry "/" type)))
                             left
                             ;; signatures and the list itself are not parts of the document
                             (for/list ([n (in-list names)] #:unless (or (hash-ref listed n #f) (string-prefix? n "META-INF/"))) (entry n (media-type n))))]))
(define (media-type name)
  (case (let ([m (regexp-match #rx"[.]([^./]*)$" name)]) (and m (string-downcase (cadr m))))
    [("xml") "text/xml"] [("rdf") "application/rdf+xml"] [("png") "image/png"] [("jpg" "jpeg") "image/jpeg"] [("gif") "image/gif"] [("bmp") "image/bmp"] [("svg") "image/svg+xml"] [else ""]))

;; ---- the check --------------------------------------------------------------------------------------

(define compared '(ends column-span row-span word-break heading word-outline align space-before space-after inserted deleted bold italic underline strike link word-font word-size word-color word-highlight
                   word-caps word-position word-hidden word-tabs))
;; Read again, the file must give the words that were wanted, in the same paragraphs, cells, lists and changes: a mistake here must not reach a person's file.
(define (check-same word odt-bytes)
  (define new (odt->package odt-bytes))
  (check-same-text (as-read word) (as-read new))
  (define (page-in p)
    (define its (docx-pages (open-docx p)))
    (cons (length its) (map (lambda (part) (part (first its))) (list page-width page-height page-top page-bottom page-left page-right))))
  (unless (andmap (lambda (a b) (<= (abs (- a b)) 2)) (page-in word) (page-in new))
    (log-warning "rackmac-odf: a page would not come out as it is here: ~a" (list (page-in word) (page-in new)))
    (cannot "the page would not have the size and the margins that it has here"))
  (define-values (a b) (values (stories-in word) (stories-in new)))
  (for* ([kind (in-list '(header footer))] [type (in-list '(default first even))])
    (define (its p all) (as-read (story-package p (hash-ref all (cons kind (if (memq type (page-types (side-of p))) type 'default)) #f))))
    (define-values (wanted got) (values (its word a) (its new b)))
    ;; where there is none shows what an empty one shows
    (unless (and (blank? wanted) (blank? got)) (check-same-text wanted got))))
(define (blank? read) (string=? (string-trim (hash-ref read 'words)) ""))
;; The document with a header or footer in the place of its text, and what that refers to among what the text does, under names of their own.
(define (story-package p path)
  (define (renamed id) (string-append "story-" id))
  (define (own e)
    (if (x? e)
        (struct-copy x e [attrs (map (lambda (a) (if (memq (car a) '(r:id r:embed r:link)) (cons (car a) (renamed (cdr a))) a)) (x-attrs e))] [kids (map own (x-kids e))])
        e))
  (define (with-root p name change) (let ([xd (package-xdoc p name)]) (package-set p name (struct-copy xdoc xd [root (change (xdoc-root xd))]))))
  (define-values (kids relations)
    (cond [path (define its (package-xdoc p (rels-name path)))
                (values (map own (x-kids (xdoc-root (package-xdoc p path))))
                        (for/list ([r (in-list (if its (x-elements (xdoc-root its)) '()))]) (struct-copy x r [attrs (with-attribute (x-attrs r) 'Id (renamed (x-attr r 'Id "")))])))]
          [else (values (list (x 'w:p '() '())) '())]))
  (with-root (with-root p "word/document.xml" (lambda (root) (struct-copy x root [kids (list (x 'w:body '() kids))])))
             (rels-name "word/document.xml") (lambda (root) (struct-copy x root [kids (append (x-kids root) relations)]))))
;; Of a picture its words and its bytes, for the name of its part is another in each document. #f for one that is only named.
(define (picture-as-read detail) (and (list? detail) (= (length detail) 5) (list (or (fourth detail) "") (fifth detail))))
(define (check-same-text wanted got)
  ;; A field whose words were changed is no field any longer, so what one of the two has as a field counts for neither.
  (define in-one (let ([a (hash-ref wanted 'in-fields)] [b (hash-ref got 'in-fields)]) (filter (lambda (i) (not (and (hash-ref a i #f) (hash-ref b i #f)))) (append (hash-keys a) (hash-keys b)))))
  (define but (sort in-one <))
  (define (without-fields key its) (if (and (pair? but) (memq key of-letters)) (runs-without its but) its))
  (define wrong
    (cond [(not (string=? (hash-ref wanted 'words) (hash-ref got 'words))) 'words]
          [(not (same-pages? (hash-ref wanted 'pages) (hash-ref got 'pages))) 'pages]
          [(not (same-sizes? (hash-ref wanted 'sizes) (hash-ref got 'sizes))) 'sizes]
          [else (for/or ([key (in-list (list* 'levels 'comments 'labels 'notes compared))])
                  (define-values (a b) (values (without-fields key (hash-ref wanted key)) (without-fields key (hash-ref got key))))
                  (and (not (equal? a b)) (not (and (eq? key 'labels) (not (and a b)))) (list key (difference a b))))]))
  (when wrong
    (log-warning "rackmac-odf: a text would not come out as it is here: ~a" wrong)
    (cannot (cond [(eq? wrong 'words) "the words would not come out as they are here"]
                  [(and (pair? wrong) (eq? (car wrong) 'labels)) "the numbers of a list would not come out as they are here"]
                  [else "it would not come out as it is here"]))))
;; One at the end of a paragraph may have become one before the next.
(define (same-pages? wanted got)
  (and (= (length wanted) (length got))
       (for/and ([w (in-list wanted)] [g (in-list got)]) (or (= (car w) (car g)) (and (cdr w) (= (add1 (car w)) (car g)))))))
;; Pixels, of which the file keeps fewer digits. A side of less than one is as none.
(define (same-sizes? wanted got)
  (define (near? a b) (if (and a b) (< (abs (- a b)) 1/20) (<= (or a b 0) 1)))
  (and (= (length wanted) (length got))
       (for/and ([w (in-list wanted)] [g (in-list got)]) (and (= (car w) (car g)) (andmap near? (cdr w) (cdr g))))))
(define (difference a b)
  (if (hash? a)
      (for/first ([k (in-list (sort (remove-duplicates (append (hash-keys a) (hash-keys b))) <))] #:unless (equal? (hash-ref a k #f) (hash-ref b k #f))) (list k (hash-ref a k #f) (hash-ref b k #f)))
      (let loop ([a a] [b b])
        (cond [(and (pair? a) (pair? b) (equal? (car a) (car b))) (loop (cdr a) (cdr b))]
              [else (list (and (pair? a) (car a)) (and (pair? b) (car b)))]))))

;; Runs, (list from to value) in order, without the letters at these places, which are in order too.
(define (runs-without runs places)
  (let loop ([runs runs] [places places])
    (cond
      [(or (null? runs) (null? places)) runs]
      [else
       (define-values (from to value at) (values (first (first runs)) (second (first runs)) (third (first runs)) (first places)))
       (cond [(< at from) (loop runs (rest places))]
             [(>= at to) (cons (first runs) (loop (rest runs) places))]
             [else (define after (loop (if (< (add1 at) to) (cons (list (add1 at) to value) (rest runs)) (rest runs)) (rest places)))
                   (if (< from at) (cons (list from at value) after) after)])])))

(define of-letters '(bold italic underline strike word-font word-size word-color word-highlight word-caps word-position word-hidden link))
;; What is compared: the words without page breaks, and by their places in these what is said of them.
(define (as-read package)
  (define t (docx->text (open-docx package)))
  (define s (word-text-string t))
  (define place (make-vector (add1 (string-length s)) 0))
  (for/fold ([n 0] #:result (vector-set! place (string-length s) n)) ([c (in-string s)] [i (in-naturals)]) (vector-set! place i n) (if (char=? c #\page) n (add1 n)))
  (define (at i) (vector-ref place i))
  (define by-key (for/fold ([h (hasheq)]) ([r (in-list (reverse (word-text-settings t)))] #:when (symbol? (third r))) (hash-update h (third r) (lambda (l) (cons r l)) '())))
  (define (settings-of key) (hash-ref by-key key '()))
  ;; Where it is said, as runs: as long as they can be, so that the same said in other pieces is the same.
  (define (runs-of key)
    (define letters? (and (memq key of-letters) #t))
    ;; what a break or an object says of its own letters is not kept
    (define (counts? c) (not (or (char=? c #\page) (and letters? (or (char=? c #\newline) (char=? c #\uFFFC))))))
    (for*/fold ([runs '()] #:result (reverse runs))
               ([r (in-list (sort (settings-of key) < #:key first))] #:unless (memv (fourth r) '(left auto #f)))
      (define v (let ([v (fourth r)]) (case key [(inserted deleted) (list (first v) (plain-time (second v)))] [(link) (if (string? v) v "")] [(word-size) (exact->inexact v)] [else v])))
      (define end (second r))
      (let loop ([i (first r)] [runs runs])
        (define from (for/first ([i (in-range i end)] #:when (counts? (string-ref s i))) i))
        (cond
          [(not from) runs]
          [else
           (define to (or (for/first ([i (in-range from end)] #:unless (counts? (string-ref s i))) i) end))
           (loop to (if (and (pair? runs) (= (second (car runs)) (at from)) (equal? (third (car runs)) v))
                        (cons (list (first (car runs)) (at to) v) (cdr runs))
                        (cons (list (at from) (at to) v) runs)))]))))
  ;; the same for the ends of paragraphs and for breaks, by their places
  (define (at-ends key) (for*/hasheqv ([r (in-list (settings-of key))] [i (in-range (first r) (second r))] #:when (char=? (string-ref s i) #\newline)) (values (at i) (fourth r))))
  (define levels (at-ends 'list-level))
  (define deleted (at-ends 'deleted))
  (define line-breaks (at-ends 'word-break))
  (define words (string-replace s "\f" ""))
  (define (ends? i) (and (char=? (string-ref words i) #\newline) (not (hash-ref line-breaks i #f))))
  ;; in a paragraph that a deleted end makes one with another
  (define (joined? i)
    (define before (for/first ([j (in-range (sub1 i) -1 -1)] #:when (ends? j)) j))
    (define end (for/first ([j (in-range i (string-length words))] #:when (ends? j)) j))
    (or (and before (hash-ref deleted before #f)) (and end (hash-ref deleted end #f))))
  (for/fold ([all (hash 'words words
                        'in-fields (for*/hasheqv ([r (in-list (settings-of 'word-field))] [i (in-range (first r) (second r))]) (values (at i) #t))
                        ;; the numbers and bullets that lists show. Until a deletion over the ends of items is answered, the two formats count them in their own ways
                        'labels (and (not (for/or ([i (in-hash-keys levels)]) (joined? i)))
                                     (for/list ([r (in-list (sort (settings-of 'word-number) < #:key first))]) (list (at (first r)) (third (fourth r)))))
                        'notes (for/list ([r (in-list (sort (settings-of 'word-object) < #:key first))] #:when (memq (first (fourth r)) '(footnote endnote image)))
                                 (define v (fourth r))
                                 (list (at (first r)) (if (eq? (first v) 'image) (list 'image (picture-as-read (third v))) v)))
                        ;; how wide and high each picture is
                        'sizes (for*/list ([r (in-list (sort (settings-of 'word-object) < #:key first))] [v (in-value (fourth r))]
                                           #:when (and (eq? (first v) 'image) (list? (third v)) (= (length (third v)) 5)))
                                 (cons (at (first r)) (take (rest (third v)) 2)))
                        ;; where each page break is, and whether it is the last thing in its paragraph
                        'pages (for/list ([c (in-string s)] [i (in-naturals)] #:when (char=? c #\page)) (cons (at i) (char=? (string-ref s (add1 i)) #\newline)))
                        ;; paragraphs that a deleted end makes one of have one place in the lists
                        'levels (for/hasheqv ([(i v) (in-hash levels)] #:unless (joined? i)) (values i v))
                        'comments (sort (for/list ([r (in-list (word-text-settings t))] #:when (and (pair? (third r)) (eq? (car (third r)) 'comment)))
                                          (define v (fourth r))
                                          (format "~s" (list (at (first r)) (at (second r)) (first v) (plain-time (second v)) (third v) (and (fourth v) #t) (and (fifth v) #t))))
                                        string<?))])
            ([key (in-list compared)])
    (hash-set all key (runs-of key))))
