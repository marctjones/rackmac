#lang racket/base
;; `(require rackmac/to-read)` in a part, which takes no grant: files of other programs that become what a .docx, a .xlsx or a .pptx file does here, and
;; so show in the same views, to read only (docs/OPEN-DOCUMENT.md, docs/OLD-OFFICE.md, docs/IWORK.md). A format is one entry in a list below, and the parts make a kind of document of each.
;; What such a document holds is the bytes of its file, so it is always written as it was. Nothing here reads or writes a file.
(require racket/contract/base (only-in "../rackmac-kernel/window.rkt" kernels-own) "elsewhere.rkt" "late.rkt")
(require-late "../rackmac-iwork/keynote.rkt" check-keynote empty-keynote-bytes read-keynote)
(require-late "../rackmac-iwork/numbers.rkt" check-numbers empty-numbers-bytes read-numbers)
(require-late "../rackmac-iwork/pages.rkt" check-pages empty-pages-bytes pages->text)
(require-late "../rackmac-odf/main.rkt" empty-odf-bytes open-odf read-odf-sheets read-odf-slides)
(require-late "../rackmac-old-office/ppt.rkt" check-ppt empty-ppt-bytes read-ppt)
(require-late "../rackmac-old-office/xls.rkt" check-xls empty-xls-bytes read-xls)
(require-late "slide-reading.rkt" slides-view->read)
(provide
 (contract-out
  ;; name: of the kind. files: patterns. doc: what it is, for the person. empty: gives the bytes of one with nothing in it. why-not: quick; a sentence for a file that
  ;; cannot be opened, or #f. read: takes its time, on another processor, for a derived; gives what the file has, or a sentence. now: the same when it was read,
  ;; or #f.
  [struct format-to-read ([name symbol?] [files (listof string?)] [doc string?] [empty (-> bytes?)] [why-not (-> bytes? (or/c #f string?))]
                          [read (-> bytes? any/c)] [now (-> bytes? any/c)])]
  [sheets-to-read (listof format-to-read?)]      ; read gives a list of sheets
  [slides-to-read (listof format-to-read?)]      ; read gives what read-slides does (slides.rkt)
  [texts-to-read (listof format-to-read?)]))     ; read gives (cons string settings), as read-docx does (docx.rkt), and is called as the file opens

(struct format-to-read (name files doc empty why-not read now))

;; read: bytes -> what is in the file, or exn:fail:user. It is kept for as long as somebody has the bytes, if keep?. An exn:fail that is no exn:fail:user is a damaged file.
(define (made name files doc empty check read #:keep? [keep? #t])
  (define kept (make-weak-hasheq))
  (define (now bytes) (let ([e (hash-ref kept bytes #f)]) (and e (ephemeron-value e))))
  (format-to-read name files doc (kernels-own (lambda () (bytes->immutable-bytes (empty))))
                  (kernels-own (lambda (bytes)
                                 (with-handlers ([exn:fail:user? exn-message]
                                                 [exn:fail? (lambda (e) (log-warning "rackmac: a file (~a) was not opened: ~a" name (exn-message e)) "This file cannot be read. It is damaged.")])
                                   (check bytes)
                                   #f)))
                  (kernels-own (lambda (bytes)
                                 (or (now bytes)
                                     (elsewhere name (lambda () (let ([v (read bytes)]) (when keep? (hash-set! kept bytes (make-ephemeron bytes v))) v))))))
                  now))

(define sheets-to-read
  (list (made 'open-sheets '("*.ods" "*.ots") "An OpenDocument spreadsheet, as LibreOffice writes it: sheets of cells, to read."
              (lambda () (empty-odf-bytes 'sheets)) (lambda (bytes) (open-odf bytes 'sheets)) read-odf-sheets)
        (made 'xls '("*.xls" "*.xlt") "A .xls file, as Excel wrote before 2007: sheets of cells, to read." empty-xls-bytes check-xls read-xls)
        (made 'apple-numbers '("*.numbers") "A Numbers spreadsheet: each of its tables, to read." empty-numbers-bytes check-numbers read-numbers)))
;; Here a reader gives a slides-view, as read-presentation does for a .pptx. What is shown is made of it, on the same processor.
(define (made-slides name files doc empty check read) (made name files doc empty check (lambda (bytes) (slides-view->read (read bytes))) #:keep? #f))
(define slides-to-read
  (list (made-slides 'open-slides '("*.odp" "*.otp") "An OpenDocument presentation, as LibreOffice writes it: slides, to read."
                     (lambda () (empty-odf-bytes 'slides)) (lambda (bytes) (open-odf bytes 'slides)) read-odf-slides)
        (made-slides 'ppt '("*.ppt" "*.pps") "A .ppt file, as PowerPoint wrote before 2007: slides, to read." empty-ppt-bytes check-ppt read-ppt)
        (made-slides 'apple-keynote '("*.key") "A Keynote presentation: slides, to read." empty-keynote-bytes check-keynote read-keynote)))
(define texts-to-read
  (list (made 'apple-pages '("*.pages") "A Pages document: its text, and the text boxes, pictures and tables of its pages, to read." #:keep? #f
              empty-pages-bytes check-pages pages->text)))
