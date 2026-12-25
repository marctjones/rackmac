#lang rackmac/part
;; The Layout menu of a .docx document: paper, margins, breaks, headers and footers, and a signature block. All of it is done to the file (file.rkt), as nothing here
;; shows pages. What is said of pages is for the sections that are selected, or the one that the caret is in.
(require racket/list racket/string rackmac/docx rackmac/documents rackmac/shell rackmac/text "file.rkt" "format.rkt" "typing.rkt")
(provide add-layout-commands!)

(define (add-layout-commands! here)
  (define (add! name title help run group order #:keys [keys #f] #:arguments [arguments '()] #:applies [applies? #f])
    (if applies?
        (add-command! here name title help run keys group order #:menu 'wordprocessor-layout #:arguments arguments #:applies applies?)
        (add-command! here name title help run keys group order #:menu 'wordprocessor-layout #:arguments arguments)))
  (register! 'menu 'wordprocessor-layout (menu-title "&Layout" 26) #:scope here)
  (add! 'wordprocessor-page-break "&Page Break" "What comes after the caret begins on a new page." page-break! 10 10 #:keys "Mod+Enter")
  (add! 'wordprocessor-section-break "&Section Break" "What comes after the caret is a section, on a new page, that can have its own paper, margins, header and footer." (section-break 'next-page) 10 20)
  (add! 'wordprocessor-section-break-here "Section Break on Sa&me Page" "What comes after the caret is a section of its own, and goes on without a new page." (section-break 'continuous) 10 30)
  (add! 'wordprocessor-remove-section-break "&Remove Section Break" "Takes out the section break that ends the paragraph here, or else the one before it. The pages stay as they were before the break."
        remove-section-break! 10 40 #:applies several?)
  (add! 'wordprocessor-insert-picture "Insert Pict&ure…" "Puts a picture from a file at the caret. One that is larger than the page has room for is made smaller." insert-picture! 15 10
        #:arguments (list (make-argument 'file file-to-read-type #:prompt "Picture")))
  (add! 'wordprocessor-paper "Paper Si&ze…" "Sets the paper that the document is for." paper! 20 10 #:arguments (list (make-argument 'paper paper-type #:prompt "Paper size")))
  (add! 'wordprocessor-margins "Mar&gins…" "Sets how much room there is round the text." margins! 20 20
        #:arguments (list (make-argument 'margins string-type #:prompt "Margins: top, bottom, left, right" #:default (lambda (ctx) (margins-said (page-here ctx))))))
  (add! 'wordprocessor-portrait "P&ortrait" "Has the page upright." (turned #f "Portrait") 20 30)
  (add! 'wordprocessor-landscape "&Landscape" "Has the page lie on its side." (turned #t "Landscape") 20 40)
  (define (add-story! name title help kind type order [applies? #f])
    (add! name title help (story! kind type) 30 order #:applies applies?
          #:arguments (list (make-argument 'words string-type #:prompt "Words, with {page}, {pages}, {tab}, {line}, and {bold} and {plain} round what is bold" #:default (lambda (ctx) (story-now ctx kind type))))))
  (define first-pages? (for-documents (lambda (document) (ormap word-section-first-page? (sections-in document)))))
  (define even-pages? (for-documents (lambda (document) (ormap word-section-even-pages? (sections-in document)))))
  (add-story! 'wordprocessor-header "&Header…" "Changes what stands above the text on each page." 'header 'default 10)
  (add-story! 'wordprocessor-footer "&Footer…" "Changes what stands below the text on each page." 'footer 'default 20)
  (add! 'wordprocessor-header-picture "Logo &in Header…" "Puts a picture from a file before the words of the header, or in the place of the one there." picture! 30 25
        #:arguments (list (make-argument 'file file-to-read-type #:prompt "Picture")))
  (add! 'wordprocessor-page-numbers "Page &Numbers" "Puts the number of the page and of all pages in the footer." page-numbers! 30 30)
  (add! 'wordprocessor-page-start "Start Page Numbers &At…" "Gives the first page of this section a number, or lets the numbers go on from the section before." page-start! 30 35
        #:arguments (list (make-argument 'number string-type #:prompt "Number of the first page, or nothing to go on from the section before"
                                         #:default (lambda (ctx) (let ([n (word-section-starts-at (section-here ctx))]) (if n (number->string n) ""))))))
  (add! 'wordprocessor-first-page "&Different First Page" "Gives the first page a header and footer of its own, or no longer." first-page! 30 40)
  (add-story! 'wordprocessor-first-header "Header of First Page…" "Changes what stands above the text on the first page." 'header 'first 50 first-pages?)
  (add-story! 'wordprocessor-first-footer "Footer of First Page…" "Changes what stands below the text on the first page." 'footer 'first 60 first-pages?)
  (add-story! 'wordprocessor-even-header "Header of Even Pages…" "Changes what stands above the text on even pages." 'header 'even 70 even-pages?)
  (add-story! 'wordprocessor-even-footer "Footer of Even Pages…" "Changes what stands below the text on even pages." 'footer 'even 80 even-pages?)
  (add! 'wordprocessor-own-header "Separate Header and Footer from Here" "Lets this section have another header and footer than the one before." separate! 30 90 #:applies several?)
  (add! 'wordprocessor-signatures "Signature &Block…" "Puts in places to sign, for one or more parties." signatures! 40 10
        #:arguments (list (make-argument 'parties string-type #:prompt "Who signs, with a semicolon between two parties"))))

;; ---- which section ------------------------------------------------------------------------------------

(define several? (for-documents (lambda (document) (> (length (sections-in document)) 1))))
(define (sections ctx)
  (define all (sections-in (context-value ctx)))
  (when (null? all) (error "The pages of this document cannot be changed here."))
  all)
(define (number-at ctx place) (min (section-at (context-value ctx) place) (sub1 (length (sections ctx)))))
(define (number-here ctx) (number-at ctx (first (context-selection ctx))))
(define (section-here ctx) (list-ref (sections ctx) (number-here ctx)))
(define (page-here ctx) (word-section-page (section-here ctx)))

;; ---- breaks ---------------------------------------------------------------------------------------------

(define (page-break! ctx)
  (define at (place-for ctx))
  (remake! ctx "Page Break" (lambda (bytes) (page-break-added bytes at (tracked ctx))))
  (go-to! ctx "Page" (+ at 2)))
(define ((section-break start) ctx)
  (untracked! ctx)
  (define at (place-for ctx))
  (define new (remade (context-value ctx) (lambda (bytes) (section-break-added bytes at start))))
  (define its
    (for*/first ([p (in-list (sort (property-set->list (document-properties new)) < #:key first))] #:when (eq? (third p) 'word-section)
                 [i (in-range (first p) (second p))] #:when (>= (add1 i) at))
      (add1 i)))
  (put-in-place! ctx "Section Break" new)
  (go-to! ctx "Section" (or its at)))
(define (remove-section-break! ctx)
  (untracked! ctx)
  (define document (context-value ctx))
  (define end (paragraph-end document (first (context-selection ctx))))
  (define ends-here? (and end (hash-ref (property-set-at (document-properties document) end) 'word-section #f)))
  (define which (if ends-here? (number-here ctx) (sub1 (number-here ctx))))
  (when (negative? which) (error "There is no section break here."))
  (remake! ctx "Remove Section Break" (lambda (bytes) (section-break-removed bytes which))))

;; ---- pages ----------------------------------------------------------------------------------------------

(define (change-pages! ctx label change)
  (untracked! ctx)
  (define which (range (number-here ctx) (add1 (number-at ctx (second (context-selection ctx))))))
  (remake! ctx label (lambda (bytes) (pages-changed bytes which change))))
(define (wide? p) (> (page-width p) (page-height p)))
(define (sized p width height) (apply page (page-start p) width height (sides p)))
(define (paper! ctx paper)
  (define-values (short long) (values (paper-short paper) (paper-long paper)))
  (change-pages! ctx "Paper Size" (lambda (p) (if (wide? p) (sized p long short) (sized p short long)))))
(define ((turned wide label) ctx)
  (change-pages! ctx label (lambda (p) (if (eq? (wide? p) wide) p (sized p (page-height p) (page-width p))))))

(define units (hash "in" 1440 "\"" 1440 "inch" 1440 "inches" 1440 "cm" (/ 1440 2.54) "mm" (/ 144 2.54) "pt" 20))
;; Paper that is measured in centimetres has its margins said so.
(define (unit-of p)
  (define short (min (page-width p) (page-height p)))
  (define its (findf (lambda (o) (< (abs (- (paper-short o) short)) 20)) papers))
  (if (and its (string-suffix? (paper-size its) "cm")) "cm" "in"))
(define (length-said twips unit)
  (define hundredths (inexact->exact (round (* 100 (/ twips (hash-ref units unit))))))
  (define-values (whole part) (quotient/remainder hundredths 100))
  (define digits (cond [(zero? part) ""] [(zero? (remainder part 10)) (format ".~a" (quotient part 10))] [(< part 10) (format ".0~a" part)] [else (format ".~a" part)]))
  (string-append (number->string whole) digits " " unit))
(define (sides p) (list (page-top p) (page-bottom p) (page-left p) (page-right p)))
(define (margins-said p) (string-join (for/list ([side (in-list (sides p))]) (length-said side (unit-of p))) ", "))
;; One length for all sides, or four. A number alone is in the unit that the prompt has. A comma with a space after it is between two of them, and one without is
;; in a number, but for four whole numbers with nothing else.
(define (lengths-of typed unit)
  (define words (string-trim typed))
  (define pieces (map string-trim (regexp-split (if (regexp-match? #px"^[0-9.]+(,[0-9.]+){3}$" words) #rx"," #px";|,\\s+") words)))
  (define (length-of s)
    (define m (regexp-match #px"^([0-9]+(?:[.,][0-9]+)?|[.,][0-9]+)\\s*([a-z\"]*)$" (string-downcase s)))
    (define scale (and m (hash-ref units (if (string=? (third m) "") unit (third m)) #f)))
    (and scale (* scale (string->number (string-append "0" (string-replace (second m) "," "."))))))
  (define its (map length-of pieces))
  (unless (and (memv (length its) '(1 4)) (andmap values its))
    (error (format "Give one length for all sides, or four, such as ~a." (if (string=? unit "cm") "2.5 cm, 2.5 cm, 2 cm, 2 cm" "1 in, 1 in, 1.25 in, 1.25 in"))))
  (if (= (length its) 1) (make-list 4 (first its)) its))
(define (margins! ctx typed)
  (define here (page-here ctx))
  (define unit (unit-of here))
  ;; a side that is as the prompt had it stays as it is in the file, to the last digit
  (define its
    (for/list ([new (in-list (lengths-of typed unit))] [said (in-list (lengths-of (margins-said here) unit))] [old (in-list (sides here))])
      (if (= new said) old new)))
  (change-pages! ctx "Margins" (lambda (p) (apply page (page-start p) (page-width p) (page-height p) its))))

;; ---- headers and footers ------------------------------------------------------------------------------------

(define (story-now ctx kind type)
  (define its (findf (lambda (s) (and (eq? (story-kind s) kind) (eq? (story-type s) type))) (word-section-stories (section-here ctx))))
  (if its (story-words its) ""))
(define ((story! kind type) ctx words)
  (untracked! ctx)
  (define n (number-here ctx))
  (when (and (eq? type 'first) (not (word-section-first-page? (section-here ctx))))
    (error "The first page of this section has the same header and footer as the others. Different First Page changes that."))
  (remake! ctx (if (eq? kind 'header) "Header" "Footer") (lambda (bytes) (story-changed bytes n kind type words))))
(define (insert-picture! ctx file)
  (define at (place-for ctx))
  (define picture (file-read file))
  (remake! ctx "Picture" (lambda (bytes) (picture-added bytes at picture "" (tracked ctx)))))
(define (picture! ctx file)
  (untracked! ctx)
  (define n (number-here ctx))
  (define picture (file-read file))
  (remake! ctx "Logo in Header" (lambda (bytes) (story-picture-added bytes n 'header 'default picture))))
(define (page-start! ctx typed)
  (untracked! ctx)
  (define words (string-trim typed))
  (define start (and (regexp-match? #px"^[0-9]{1,5}$" words) (string->number words)))
  (unless (or start (string=? words "")) (error "Give a number, such as 1, or nothing."))
  (define n (number-here ctx))
  (remake! ctx "Start Page Numbers" (lambda (bytes) (page-start-changed bytes n start))))
(define (page-numbers! ctx)
  (untracked! ctx)
  (define n (number-here ctx))
  (remake! ctx "Page Numbers" (lambda (bytes) (page-numbers-added bytes n))))
(define (first-page! ctx)
  (untracked! ctx)
  (define-values (n on?) (values (number-here ctx) (word-section-first-page? (section-here ctx))))
  (remake! ctx "Different First Page" (lambda (bytes) (first-page-changed bytes n (not on?)))))
(define (separate! ctx)
  (untracked! ctx)
  (define n (number-here ctx))
  (remake! ctx "Separate Header and Footer" (lambda (bytes) (stories-separated bytes n))))

;; ---- signatures -----------------------------------------------------------------------------------------------

(define (signatures! ctx typed)
  (define parties (filter (lambda (s) (not (string=? s ""))) (map string-normalize-spaces (string-split typed ";"))))
  (when (null? parties) (error "A signature block needs a name."))
  (define at (place-for ctx))
  (remake! ctx "Signature Block" (lambda (bytes) (signatures-added bytes at parties (tracked ctx)))))
