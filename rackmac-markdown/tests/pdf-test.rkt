#lang racket/base
;; The PDF renderer (mdlib-pdf #402). Pagination's two rules on `paginate`'s output, over many
;; page heights: a heading is never the last thing on a page, and a box's rows arrive whole and
;; in order (so a code block splits only between lines); every page's rows fit it unless one
;; row alone is taller than a page. Then a PDF written headless, its page count read back from
;; the file as #279's test reads it (tests/pdf-export-test.rkt in the app), and a 40-page note
;; under #279's 3 s budget.
(require racket/class racket/file racket/list racket/port racket/runtime-path racket/string rackunit
         file/gunzip
         "../main.rkt" "../layout.rkt" "../pdf.rkt" "doc-gen.rkt" "ext-corpus.rkt")

(define-runtime-path fixtures "fixtures")

;; --- the fake measurer of layout-test.rkt -----------------------------------------------------

(define (size-of base) (case base [(heading-1) 24] [(heading-2) 20] [(heading-3) 17] [(heading-4) 15]
                         [(heading-5) 13] [(heading-6) 12] [(code) 11] [else 12]))
(define fake-dc
  (new (class object%
         (define/public (get-text-extent s font [combine? #f] [offset 0])
           (define size (size-of (car font)))
           (values (* (string-length s) size 1/2) (* size 6/5) (* size 1/4) 0))
         (super-new))))
(define (boxes-of md width)
  (layout-document (parse-document md #:extensions all-extensions) fake-dc #:width width
                   #:fonts (lambda (b bold? italic?) (list b bold? italic?))))

;; --- pagination ---------------------------------------------------------------------------------

;; The run of headings around heading box `h`, with the gaps between and the first row after it.
(define (group-taller-than? boxes h height)
  (define v (list->vector boxes))
  (define i (for/first ([b (in-vector v)] [k (in-naturals)] #:when (eq? b h)) k))
  (define start (let back ([j i]) (if (and (> j 0) (eq? (lbox-kind (vector-ref v (sub1 j))) 'heading)) (back (sub1 j)) j)))
  (let loop ([j start] [total 0.0] [prev #f])
    (cond
      [(>= j (vector-length v)) (> total height)]
      [else
       (define b (vector-ref v j))
       (define g (if prev (max (lbox-space-after prev) (lbox-space-before b)) 0.0))
       (if (eq? (lbox-kind b) 'heading)
           (loop (add1 j) (+ total g (for/sum ([r (lbox-rows b)]) (lrow-height r))) b)
           (> (+ total g (if (pair? (lbox-rows b)) (lrow-height (car (lbox-rows b))) 0.0)) height))])))

(define (check-pages boxes height name)
  (define pages (paginate boxes #:height height))
  (with-check-info (['document name] ['height height])
    ;; rows arrive whole, in order, each box's exactly once
    (check-equal? (append* (for/list ([p (in-list pages)]) (append* (map frag-rows p))))
                  (append* (map lbox-rows boxes)))
    (check-equal? (remove-duplicates (for*/list ([p (in-list pages)] [f (in-list p)]) (frag-box f)) eq?)
                  (filter (lambda (b) (pair? (lbox-rows b))) boxes))
    (for ([p (in-list pages)] [k (in-naturals)])
      (define last-frag (last p))
      ;; a heading never ends a page, unless the document ends with it or no page could hold
      ;; it with the headings around it and a line of what follows
      (when (and (< k (sub1 (length pages))) (not (group-taller-than? boxes (frag-box last-frag) height)))
        (check-not-equal? (lbox-kind (frag-box last-frag)) 'heading (format "page ~a ends with a heading" (add1 k))))
      ;; the page holds its rows, unless one row alone is taller than a page
      (for ([f (in-list p)])
        (define bottom (+ (frag-y f) (for/sum ([r (frag-rows f)]) (lrow-height r))))
        (check-true (or (<= bottom (+ height 1e-6))
                        (and (= 1 (length p)) (= 1 (length (frag-rows f)))))
                    (format "page ~a overflows (~a)" (add1 k) bottom)))
      ;; frags on a page go down the page
      (check-true (apply <= (map frag-y p))))))

(test-case "pagination: a heading never ends a page; rows whole and in order"
  ;; headings that fall right at page bottoms, chains of headings, long code blocks
  (define note
    (string-append*
     (for/list ([i 40])
       (string-append (format "# Part ~a\n\n## Section ~a\n\n" i i)
                      (string-join (for/list ([k (add1 (modulo i 4))]) "Some words of prose that wrap across lines here.") " ")
                      "\n\n" (if (= 0 (modulo i 3)) (string-append "```\n" (string-join (for/list ([k 30]) (format "line ~a" k)) "\n") "\n```\n\n") "")
                      "- a\n- b\n\n"))))
  (define boxes (boxes-of note 300))
  ;; from 100 pt: a page must hold a heading, the heading after it and a line (85 pt here)
  (for ([h (in-range 100 400 7)]) (check-pages boxes h (format "note at ~a" h)))
  (for ([seed (in-range 1 101)])
    (check-pages (boxes-of (generate-document seed) 200) (+ 120 (* 3 (modulo seed 50))) (format "seed ~a" seed)))
  (check-pages (boxes-of ext-note 250) 120 "ext-note"))

(test-case "a code block taller than a page splits between its lines"
  (define code (string-append "```\n" (string-join (for/list ([k 200]) (format "(line ~a)" k)) "\n") "\n```\n"))
  (define boxes (boxes-of code 300))
  (define pages (paginate boxes #:height 300))
  (check-true (> (length pages) 5))
  (check-true (for*/and ([p pages] [f p]) (eq? (frag-box f) (car boxes))))
  (check-equal? (for/sum ([p pages]) (length (frag-rows (car p)))) 200))

(test-case "a heading at the bottom of a page moves to the next with what follows"
  ;; fill a page almost to the bottom, then a heading and a paragraph
  (define filler (string-join (for/list ([k 14]) (format "para ~a" k)) "\n\n"))
  (define boxes (boxes-of (string-append filler "\n\n# Heading\n\nAfter it.\n") 300))
  (for ([h (in-range 200 330 3)])
    (define pages (paginate boxes #:height h))
    (define heading-page (for/first ([p pages] [k (in-naturals)] #:when (for/or ([f p]) (eq? (lbox-kind (frag-box f)) 'heading))) k))
    (define after-page (for/first ([p pages] [k (in-naturals)]
                                   #:when (for/or ([f p]) (and (paragraph? (lbox-node (frag-box f)))
                                                               (eq? (frag-box f) (last boxes)))))
                         k))
    (check-equal? heading-page after-page (format "height ~a" h))))

;; --- a real PDF ---------------------------------------------------------------------------------

;; cairo puts page objects in compressed object streams, so every Flate stream is inflated and
;; searched along with the plain bytes (as tests/pdf-export-test.rkt does in the app).
(define (pdf-texts file)
  (define bs (file->bytes file))
  (cons bs
        (for/list ([m (in-list (regexp-match-positions* #rx#"(?<!end)stream\r?\n" bs))]
                   #:when (and (< (+ (cdr m) 2) (bytes-length bs)) (= (bytes-ref bs (cdr m)) #x78)))
          (with-handlers ([exn:fail? (lambda (e) #"")])
            (define in (open-input-bytes bs))
            (file-position in (+ 2 (cdr m)))
            (with-output-to-bytes (lambda () (inflate in (current-output-port))))))))
(define (pdf-page-count file)
  (for/sum ([t (in-list (pdf-texts file))]) (length (regexp-match* #rx#"/Type */Page[^s]" t))))
(define (pdf-media-box file)
  (for/or ([t (in-list (pdf-texts file))])
    (define m (regexp-match #rx#"/MediaBox *\\[ *0 +0 +([0-9.]+) +([0-9.]+) *\\]" t))
    (and m (list (string->number (bytes->string/utf-8 (cadr m))) (string->number (bytes->string/utf-8 (caddr m)))))))

(define dir (make-temporary-file "rackmac-markdown-pdf~a" 'directory))

(test-case "a note becomes a PDF, headless; the file's page count is the one returned"
  (define out (build-path dir "ext-note.pdf"))
  (define n (document->pdf (parse-document ext-note #:extensions all-extensions) out))
  (check-true (regexp-match? #rx#"^%PDF-" (file->bytes out)))
  (check-equal? (pdf-page-count out) n)
  (check-equal? (pdf-media-box out) '(612 792))
  (define a4 (build-path dir "ext-note-a4.pdf"))
  (define n4 (document->pdf (parse-document ext-note #:extensions all-extensions) a4 #:paper '(595 . 842)))
  (check-equal? (pdf-media-box a4) '(595 842))
  (check-equal? (pdf-page-count a4) n4)
  (define empty (build-path dir "empty.pdf"))
  (check-equal? (document->pdf (parse-document "") empty) 1 "an empty document is one blank page")
  (check-equal? (pdf-page-count empty) 1))

(test-case "a 40-page note in under 3 s of CPU (#279's budget)"
  (define slack (if (getenv "CI") 5 1))
  (define text (file->string (build-path fixtures "notes-150k.md")))
  (define doc (parse-document text #:extensions all-extensions))
  (define out (build-path dir "notes.pdf"))
  (define t0 (current-process-milliseconds))
  (define pages (document->pdf doc out))
  (define ms (- (current-process-milliseconds) t0))
  (printf "pdf-test: notes-150k.md, ~a pages in ~a ms CPU\n" pages ms)
  (check-true (>= pages 40) (format "~a pages" pages))
  (check-true (< (* ms (/ 40 pages)) (* slack 3000)) (format "~a ms for ~a pages" ms pages))
  (check-equal? (pdf-page-count out) pages))
