#lang racket/base
;; The core spike's large-file check (docs/RICH-DOCUMENTS-DESIGN.md §7.2, check 2): a generated
;; 10 MB word/document.xml through the whole model -- read the package, build the model, write
;; it back forced through the writer, read that again -- with the time of each step and the
;; round trip still exact. Also the formatting and numbering passes over it.
;;     racket rackmac-docx/tests/bench.rkt          ; prints the numbers
;;     raco test rackmac-docx/tests/bench.rkt       ; asserts the budgets with a 3x margin
(require racket/list racket/string rackunit
         "../package.rkt" "../xml.rkt" "../model.rkt" "../revisions.rkt" "../styles.rkt" "../numbering.rkt" "../text.rkt"
         "build.rkt")
(provide run-bench run-text-bench)

(define para
  (string-append
   "<w:p w14:paraId=\"1A2B3C4D\" w:rsidR=\"00AB12CD\"><w:pPr><w:pStyle w:val=\"BodyText\"/><w:jc w:val=\"both\"/>"
   "<w:numPr><w:ilvl w:val=\"1\"/><w:numId w:val=\"1\"/></w:numPr></w:pPr>"
   "<w:r><w:rPr><w:b/></w:rPr><w:t>Section 1.01</w:t></w:r>"
   "<w:r><w:t xml:space=\"preserve\"> The Parties agree that the Company shall indemnify &amp; hold harmless each </w:t></w:r>"
   "<w:ins w:id=\"7\" w:author=\"A\" w:date=\"2026-10-01T00:00:00Z\"><w:r><w:t xml:space=\"preserve\">present and future </w:t></w:r></w:ins>"
   "<w:del w:id=\"8\" w:author=\"A\" w:date=\"2026-10-01T00:00:00Z\"><w:r><w:delText>former </w:delText></w:r></w:del>"
   "<w:r><w:t>Affiliate.</w:t></w:r></w:p>"))

(define numbering
  (string-append "<?xml version=\"1.0\"?><w:numbering " wml-namespaces "><w:abstractNum w:abstractNumId=\"0\">"
                 "<w:lvl w:ilvl=\"0\"><w:start w:val=\"1\"/><w:numFmt w:val=\"upperRoman\"/><w:lvlText w:val=\"Article %1\"/></w:lvl>"
                 "<w:lvl w:ilvl=\"1\"><w:start w:val=\"1\"/><w:numFmt w:val=\"decimalZero\"/><w:isLgl/><w:lvlText w:val=\"Section %1.%2\"/></w:lvl>"
                 "</w:abstractNum><w:num w:numId=\"1\"><w:abstractNumId w:val=\"0\"/></w:num></w:numbering>"))

(define (ms thunk) (define t0 (current-inexact-milliseconds)) (define v (thunk)) (values v (- (current-inexact-milliseconds) t0)))

(define (run-bench #:mb [mb 10])
  (define n (quotient (* mb 1024 1024) (string-length para)))
  (define body (string-append (string-append* (for/list ([i (in-range n)]) para)) "<w:sectPr/>"))
  (define bytes0 (package->bytes (make-package (doc-xml body) #:parts (list (cons "word/numbering.xml" numbering)))))
  (collect-garbage)
  (define-values (pk t-unzip) (ms (lambda () (read-package bytes0))))
  (define xml-bytes (bytes-length (package-ref pk "word/document.xml")))
  (define-values (d t-open) (ms (lambda () (open-docx pk))))
  (define-values (out t-save) (ms (lambda () (docx->bytes d #:force? #t))))
  (define-values (d2 t-reopen) (ms (lambda () (open-docx out))))
  (define-values (acc t-accept) (ms (lambda () (accept-all (docx-body d)))))
  (define-values (labels t-number) (ms (lambda () (docx-numbering-labels d))))
  (define f (docx-formatting d))
  (define-values (_ t-format) (ms (lambda () (for* ([p (in-list (all-paragraphs (docx-body d)))] [k (in-list (para-kids p))] #:when (run? k))
                                                (run-format f p k)))))
  (define same? (not (canonical-difference (package-xdoc pk "word/document.xml") (package-xdoc (read-package out) "word/document.xml"))))
  (hash 'paragraphs n 'xml-mb (/ (round (* 10 (/ xml-bytes 1048576.0))) 10.0) 'unzip t-unzip 'open t-open 'save t-save 'reopen t-reopen
        'accept-all t-accept 'numbering t-number 'run-formatting t-format 'round-trip? same?
        'labels (hash-count labels) 'peak-mb (quotient (current-memory-use 'peak) 1048576)))

;; Opening for the word processor: about 200 pages, which is 400 kB of words, from bytes to a text with properties.
(define (run-text-bench #:paragraphs [n 2000])
  (define bytes0
    (package->bytes (make-package (doc-xml (string-append (string-append* (for/list ([_ (in-range n)]) para)) "<w:sectPr/>"))
                                  #:parts (list (cons "word/numbering.xml" numbering)))))
  (collect-garbage)
  (define-values (d t-open) (ms (lambda () (open-docx bytes0))))
  (define-values (t t-text) (ms (lambda () (docx->text d))))
  (hash 'characters (string-length (word-text-string t)) 'settings (length (word-text-settings t)) 'open t-open 'text t-text))

(module+ main
  (define t (run-text-bench))
  (for ([k '(characters settings open text)]) (printf "200 pages, ~a: ~a\n" k (let ([v (hash-ref t k)]) (if (exact? v) v (exact-round* v)))))
  (define r (run-bench))
  (for ([k '(paragraphs xml-mb unzip open save reopen accept-all numbering run-formatting round-trip? labels peak-mb)])
    (printf "~a: ~a\n" k (let ([v (hash-ref r k)]) (if (real? v) (if (exact? v) v (exact-round* v)) v)))))
(define (exact-round* v) (/ (round (* 10 v)) 10.0))

(module+ test
  (define r (run-bench))
  (check-true (hash-ref r 'round-trip?) "the 10 MB document still round-trips exactly")
  (check-true (>= (hash-ref r 'xml-mb) 9.5))
  ;; Budgets with a 3x margin over this Mac's numbers (design §7.2: under 1 s to read, under 1 s to
  ;; write, for the XML alone); CI runners are slower, so they get 5x more.
  (define margin (if (getenv "CI") 15 3))
  (check-true (< (hash-ref r 'open) (* margin 1500)) (format "open ~a ms" (hash-ref r 'open)))
  (check-true (< (hash-ref r 'save) (* margin 1000)) (format "save ~a ms" (hash-ref r 'save)))
  (check-true (= (hash-ref r 'labels) (hash-ref r 'paragraphs)) "every paragraph numbered"))
