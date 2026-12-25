#lang racket/base
;; `(require rackmac/to-read)` in a part, which takes no grant: files of other programs that become what a Word, an Excel or a PowerPoint file does here, and
;; so show in the same views, to read only (docs/OPEN-DOCUMENT.md, docs/OLD-OFFICE.md, docs/IWORK.md). A format is one entry in a list below, and the parts make a kind of document of each.
;; What such a document holds is the bytes of its file, so it is always written as it was. Nothing here reads or writes a file.
(require racket/contract/base "../rackmac-iwork/keynote.rkt" "../rackmac-iwork/numbers.rkt" "../rackmac-iwork/pages.rkt" "../rackmac-odf/main.rkt" "../rackmac-old-office/ppt.rkt" "../rackmac-old-office/xls.rkt" (only-in "../rackmac-sheets/main.rkt" sheet?)
         (only-in "../rackmac-kernel/window.rkt" kernels-own) "elsewhere.rkt" (only-in "slide-view.rkt" slides-view->shown))
(provide
 (contract-out
  ;; name: of the kind. files: patterns. doc: what it is, for the person. empty: the bytes of one with nothing in it. why-not: quick; a sentence for a file that
  ;; cannot be opened, or #f. read: takes its time, on another processor, for a derived; gives what the file has, or a sentence. now: the same when it was read,
  ;; or #f.
  [struct format-to-read ([name symbol?] [files (listof string?)] [doc string?] [empty bytes?] [why-not (-> bytes? (or/c #f string?))]
                          [read (-> bytes? any/c)] [now (-> bytes? any/c)])]
  [sheets-to-read (listof format-to-read?)]      ; read gives a list of sheets
  [slides-to-read (listof format-to-read?)]      ; read gives what read-shown-slides does (slides.rkt)
  [texts-to-read (listof format-to-read?)]))     ; read gives (cons string settings), as read-docx does (docx.rkt), and is called as the file opens

(struct format-to-read (name files doc empty why-not read now))

;; read: bytes -> what is in the file, or exn:fail:user. It is kept for as long as somebody has the bytes, if keep?. An exn:fail that is no exn:fail:user is a damaged file.
(define (made name files doc empty check read #:keep? [keep? #t])
  (define kept (make-weak-hasheq))
  (define (now bytes) (let ([e (hash-ref kept bytes #f)]) (and e (ephemeron-value e))))
  (format-to-read name files doc (bytes->immutable-bytes empty)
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
              (empty-odf-bytes 'sheets) (lambda (bytes) (open-odf bytes 'sheets)) read-odf-sheets)
        (made 'old-excel '("*.xls" "*.xlt") "An Excel file from before 2007: sheets of cells, to read." (empty-xls-bytes) check-xls read-xls)
        (made 'apple-numbers '("*.numbers") "A Numbers spreadsheet: each of its tables, to read." (empty-numbers-bytes) check-numbers read-numbers)))
;; Here a reader gives a slides-view, as read-presentation does for a .pptx. What is shown is made of it, on the same processor.
(define (made-slides name files doc empty check read) (made name files doc empty check (lambda (bytes) (slides-view->shown (read bytes))) #:keep? #f))
(define slides-to-read
  (list (made-slides 'open-slides '("*.odp" "*.otp") "An OpenDocument presentation, as LibreOffice writes it: slides, to read."
                     (empty-odf-bytes 'slides) (lambda (bytes) (open-odf bytes 'slides)) read-odf-slides)
        (made-slides 'old-powerpoint '("*.ppt" "*.pps") "A PowerPoint file from before 2007: slides, to read." (empty-ppt-bytes) check-ppt read-ppt)
        (made-slides 'apple-keynote '("*.key") "A Keynote presentation: slides, to read." (empty-keynote-bytes) check-keynote read-keynote)))
(define texts-to-read
  (list (made 'open-text '("*.odt" "*.ott") "An OpenDocument text, as LibreOffice writes it: paragraphs, tables and what is in them, to read." #:keep? #f
              (empty-odf-bytes 'text) (lambda (bytes) (open-odf bytes 'text)) odt->text)
        (made 'apple-pages '("*.pages") "A Pages document: its text, and the text boxes, pictures and tables of its pages, to read." #:keep? #f
              (empty-pages-bytes) check-pages pages->text)))
