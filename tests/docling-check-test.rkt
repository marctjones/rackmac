#lang racket/base
;; Check Conversion (docs/DOCLING-MODE-DESIGN.md §11.5): the checks (docling/check.rkt, pure, #517) on
;; small documents and, with RACKMAC_DOCLING_SAMPLES, on the real samples; the marks and fixes in the
;; editor (#517, #518), each fix one undo step that writes only what Docling can say.
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/file racket/class racket/list racket/string
         "../rackmac/editor.rkt" "../rackmac/settings.rkt" "../rackmac/modes.rkt" "../rackmac/ext/docling/lang-docling.rkt" "../rackmac/command.rkt"
         "../rackmac/ext/docling/docling-view.rkt" "docling-page-util.rkt"
         "../rackmac/ext/docling/model/json.rkt" "../rackmac/ext/docling/model/model.rkt" "../rackmac/ext/docling/model/check.rkt" "../rackmac/ext/docling/model/sync.rkt"
         "docling-build.rkt" "docling-oracle.rkt")

(define dir (make-temporary-file "rackmac-docling-check~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string dir)))

(define (doc-of text) (string->jdoc text))
(define (marks-of text) (let ([d (doc-of text)]) (check-blocks (docling-blocks d) d)))
(define (kinds-of text) (map (lambda (m) (cons (mark-index m) (mark-kind m))) (marks-of text)))
(define (open-text text) (let ([b (open-file! (write-docling-file dir text))]) (set-current-buffer! b) b))
(define (open-sample name) (let ([b (open-file! (sample-path name))]) (set-current-buffer! b) b))
(define (saved b) (string->jdoc (bytes->string/utf-8 (send b file-bytes))))
(define (unchanged? b) (equal? (send b file-bytes) (file->bytes (send b get-path))))
(define (body-doc . items) (docling-doc->string items #:body (for/list ([k (in-range (length items))]) (format "#/texts/~a" k))))
(define bold '(("bold" . #t)))

;; ---- the checks ----------------------------------------------------------------------------------------

(test-case "a short bold line alone is marked as a heading; a sentence, a label with a colon or a long line is not"
  (check-equal? (kinds-of (body-doc (txt "#/body" "text" "NOTE 1 - ORGANIZATION AND OPERATIONS" #:formatting bold)
                                    (txt "#/body" "text" "Plain body text.")
                                    (txt "#/body" "text" "Recent Accounting Standard Not Yet Adopted:" #:formatting bold)
                                    (txt "#/body" "text" "A bold sentence that ends with a full stop." #:formatting bold)
                                    (txt "#/body" "text" (string-join (make-list 14 "word")) #:formatting bold)))
                '((0 . heading))))

(test-case "a paragraph with no closing punctuation followed by one in lower case is marked as split"
  (check-equal? (kinds-of (body-doc (txt "#/body" "text" "voting rights, and right")
                                    (txt "#/body" "text" "to notice of certain corporate actions.")
                                    (txt "#/body" "text" "A new sentence.")))
                '((1 . split))))

(test-case "no title and a heading at the top of page 1: the title read as a heading"
  (define d (docling-doc->string (list (txt "#/body" "section_header" "TableFormer" #:level 1 #:prov (list (prov-at 1)))
                                       (txt "#/body" "section_header" "Abstract" #:level 1 #:prov (list (prov-at 1))))
                                 #:body '("#/texts/0" "#/texts/1") #:origin "application/pdf" #:pages '(1)))
  (check-equal? (kinds-of d) '((0 . no-title))))

(test-case "\"Figure 1:\" as text next to a picture is marked as a caption; elsewhere it is not"
  (define d (docling-doc->string (list (txt "#/body" "text" "Figure 1: a duck") (txt "#/body" "text" "Figure 2: alone") (pic "#/body"))
                                 #:body '("#/pictures/0" "#/texts/0" "#/texts/1")))
  (check-equal? (kinds-of d) '((1 . caption))))

(test-case "accents apart from their letters, letter-spaced words, empty formulas"
  (define d (docling-doc->string
             (list (txt "#/body" "text" "Faculdade de Ciˆencias, Polit´ecnico")
                   (txt "#/body" "section_header" "A R T I C L E I N F O" #:level 1)
                   (txt "#/body" "formula" "" #:orig "lbox = λiou")
                   (txt "#/body" "code" "x = a`b"))                      ; code is not checked for accents
             #:body '("#/texts/0" "#/texts/1" "#/texts/2" "#/texts/3")))
  (check-equal? (map cdr (kinds-of d)) '(accents letter-spacing formula))
  (check-equal? (fix-accents "Ciˆencias, Polit´ecnico, Fundaç˜ao") "Ciências, Politécnico, Fundação")
  (check-equal? (remove-letter-spacing "A R T I C L E I N F O, and a b c") "ARTICLEINFO, and a b c"))

(test-case "text inside a picture is marked once, on its first paragraph"
  (define d (docling-doc->string (list (txt "#/pictures/0" "text" "42") (txt "#/pictures/0" "text" "17")
                                       (pic "#/body" #:children '("#/texts/0" "#/texts/1")))
                                 #:body '("#/pictures/0")))
  (check-equal? (kinds-of d) '((1 . picture-text))))

(test-case "a check turned off in Settings does not run"
  (define d (doc-of (body-doc (txt "#/body" "text" "SHORT BOLD" #:formatting bold))))
  (check-equal? (check-blocks (docling-blocks d) d #:enabled '(split)) '()))

;; ---- in the editor ---------------------------------------------------------------------------------------

(define tenq-like
  (body-doc (txt "#/body" "text" "NOTE 1 - ORGANIZATION" #:formatting bold)
            (txt "#/body" "text" "The Company holds shares of Series B and right")
            (txt "#/body" "text" "to notice of certain corporate actions.")
            (txt "#/body" "text" "Faculdade de Ciˆencias")
            (txt "#/body" "section_header" "A R T I C L E I N F O" #:level 1)
            (txt "#/body" "formula" "" #:orig "x = y")))

(test-case "Check Conversion turns Structure on, marks, and goes to the first mark"
  (setting-set! 'docling-show-labels #f)
  (define b (open-text tenq-like))
  (run-command 'docling-check-conversion)
  (check-true (setting-ref 'docling-show-labels) "Structure")
  (check-equal? (length (docling-marks b)) 5)
  (check-equal? (position-paragraph b (page-caret b)) 0 "the caret on the first mark")
  (run-command 'docling-next-mark)
  (check-equal? (position-paragraph b (page-caret b)) 2)
  (run-command 'docling-previous-mark)
  (check-equal? (position-paragraph b (page-caret b)) 0)
  (check-true (unchanged? b) "checking changes nothing")
  (kill-buffer! b)
  (setting-set! 'docling-show-labels #f))

(define (fix-at! b p)
  (send (pg b) set-position (add1 (paragraph-start b p)))
  (run-command 'docling-fix-mark))

(test-case "Fix This: a heading, a join, composed accents, closed letter spacing, the formula's original text — each one undo step"
  (define b (open-text tenq-like))
  (run-command 'docling-check-conversion)
  (define (texts) (for/list ([x (in-list (docling-blocks (saved b)))]) (cons (block-label x) (string-join (map run-text (block-runs x)) " "))))
  (define before (send b file-bytes))
  ;; from the bottom up, so the paragraphs above keep their numbers
  (fix-at! b 5)
  (check-equal? (last (texts)) '("formula" . "x = y"))
  (fix-at! b 4)
  (check-equal? (list-ref (texts) 4) '("section_header" . "ARTICLEINFO"))
  (fix-at! b 3)
  (check-equal? (list-ref (texts) 3) '("text" . "Faculdade de Ciências"))
  (fix-at! b 2)
  (check-equal? (list-ref (texts) 1) '("text" . "The Company holds shares of Series B and right to notice of certain corporate actions."))
  (fix-at! b 0)
  (check-equal? (car (texts)) '("section_header" . "NOTE 1 - ORGANIZATION"))
  (check-equal? (tree-problems (saved b)) '())
  (check-equal? (validate-with-docling-core (list (bytes->string/utf-8 (send b file-bytes)))) '()
                "docling-core loads the fixed file (when installed)")
  (for ([_ (in-range 5)]) (send (pg b) undo))
  (check-equal? (send b file-bytes) before "five fixes, five undos")
  (kill-buffer! b)
  (setting-set! 'docling-show-labels #f))

(test-case "Delete Text in Picture removes exactly that picture's text; one undo brings it back"
  (define d (docling-doc->string (list (txt "#/body" "text" "Before")
                                       (txt "#/pictures/0" "caption" "Figure 1")
                                       (txt "#/pictures/0" "text" "42") (txt "#/pictures/0" "text" "17")
                                       (txt "#/body" "text" "After")
                                       (pic "#/body" #:children '("#/texts/1" "#/texts/2" "#/texts/3") #:captions '("#/texts/1")))
                                 #:body '("#/texts/0" "#/pictures/0" "#/texts/4")))
  (define b (open-text d))
  (run-command 'docling-check-conversion)
  (define p (for/first ([p (in-range (last-paragraph b))] #:when (docling-paragraph-mark b p)) p))
  (check-not-false p)
  (fix-at! b p)
  (define s (saved b))
  (check-equal? (map (lambda (t) (jref t "text")) (jref (jdoc-value s) "texts")) '("Before" "Figure 1" "After"))
  (check-equal? (map (lambda (c) (jref c "$ref")) (jref (docling-item s "#/pictures/0") "children")) '("#/texts/1"))
  (check-equal? (tree-problems s) '())
  (check-equal? (validate-with-docling-core (list (bytes->string/utf-8 (send b file-bytes)))) '())
  (send (pg b) undo)
  (check-true (unchanged? b))
  (kill-buffer! b)
  (setting-set! 'docling-show-labels #f))

;; ---- the samples -------------------------------------------------------------------------------------------

(when samples-dir
  (define (sample-marks name)
    (define d (string->jdoc (file->string (sample-path name))))
    (define bs (docling-blocks d #:furniture? #f #:picture-text? #f))
    (for/list ([m (in-list (check-blocks bs d))])
      (list (mark-kind m) (string-join (map run-text (block-runs (list-ref bs (mark-index m)))) " "))))
  (define (marked? ms kind prefix) (for/or ([m (in-list ms)]) (and (eq? (car m) kind) (string-prefix? (cadr m) prefix))))
  (test-case "samples: the 10-Q's headings and its split sentence"
    (define ms (sample-marks "grve_10q_htm.xml.json"))
    (check-true (marked? ms 'heading "NOTE 1 - ORGANIZATION AND OPERATIONS"))
    (check-true (marked? ms 'heading "NOTE 2 - SUMMARY OF SIGNIFICANT ACCOUNTING POLICIES"))
    (check-true (marked? ms 'split "to notice of certain corporate actions")))
  (test-case "samples: the arXiv paper's title and its four formulas"
    (define ms (sample-marks "2203.01017v2.json"))
    (check-true (marked? ms 'no-title "TableFormer: Table Structure Understanding with Transformers."))
    (check-equal? (length (filter (lambda (m) (eq? (car m) 'formula)) ms)) 4))
  (test-case "samples: Elsevier's accents and letter spacing; the Word sample's caption"
    (define ms (sample-marks "elsevier-00.json"))
    (check-true (for/or ([m (in-list ms)]) (and (eq? (car m) 'accents) (string-contains? (cadr m) "Ciˆencias"))))
    (check-true (marked? ms 'letter-spacing "A R T I C L E I N F O"))
    (check-true (marked? (sample-marks "word_sample.docx.json") 'caption "Figure 1: This is a cute duckling")))
  (test-case "samples: the patent, cleanly converted, gets no heading or split marks"
    (define ms (sample-marks "ipa20180000016.json"))
    (check-false (for/or ([m (in-list ms)]) (memq (car m) '(heading split))) (format "~s" (take ms (min 3 (length ms)))))))
(unless samples-dir
  (displayln "docling-check-test: RACKMAC_DOCLING_SAMPLES is not set; the sample checks are skipped."))

(test-case "Fix This keeps a soft return in the paragraph it fixes, and the text past it"
  (define b (open-text (body-doc (txt "#/body" "text" "Faculdade de Ciˆencias\nPolit´ecnico do Porto"))))
  (run-command 'docling-check-conversion)
  (fix-at! b 0)
  (check-equal? (map (lambda (x) (string-join (map run-text (block-runs x)) " ")) (docling-blocks (saved b)))
                '("Faculdade de Ciências\nPolitécnico do Porto") "both lines, composed, the break kept")
  (send (pg b) undo)
  (check-true (unchanged? b) "one undo")
  (kill-buffer! b))
