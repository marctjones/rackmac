#lang racket/base
;; `(require rackmac/pdf)` in a part with (view elements): what is in a PDF file (docs/PDF.md). Nothing here reads PDF: a program kept apart does (pdf-program.rkt), and its
;; answers come from rackmac-pdf. The PDF part draws the pages, follows links and keeps the place, as every part does (a document-pane, entries.rkt).
;;
;; Everything that waits for that program is here, and three things about an element that a part has no name of Rally's for: the press of a page, each frame of the window, and
;; what a screen reader hears of a page.
(require racket/contract/base racket/match
         (only-in "../rally/rally/draw.rkt" pixels->picture) (only-in "../rally/rally/main.rkt" call-soon)
         (only-in "../rally/rally/element.rkt" claim-press! element-root-of root-add-frame-hook! root-remove-frame-hook! semantics)
         (only-in "../rackmac-elements/handed.rkt" handed provide-handed) (only-in "../rackmac-kernel/window.rkt" handed-over-ended? kernels-own)
         "../rackmac-pdf/main.rkt" "../rackmac-pdf/words.rkt" "pdf-place.rkt" "pdf-program.rkt")
(define count/c exact-nonnegative-integer?)
(provide
 shown-pdf? pdf-heading-level pdf-heading-title pdf-heading-page pdf-heading-top
 shown-pdf-sizes
 pdf-words? pdf-words-text pdf-link? pdf-link-boxes pdf-link-target
 pdf-area pdf-area?
 words-place-at words-at? words-boxes words-word-at words-line-at words-find
 units-a-point smallest-zoom largest-zoom pages-placed? pages-placed-sizes pages-placed-zoom pages-placed-tops pages-placed-width pages-placed-height
 place-pages page-width page-height page-at pages-between fitting-zoom next-zoom offset-after tiles-between
 (contract-out
  ;; It takes its time: for a derived. A string says why the file cannot be shown.
  [read-shown-pdf (-> bytes? (or/c string? shown-pdf?))]
  [shown-pdf-read (-> bytes? (or/c #f shown-pdf?))]             ; what that gave for these very bytes, while somebody has them
  [shown-pdf-locked? (-> shown-pdf? boolean?)]                  ; it has a password, which nobody gave yet
  [shown-pdf-count (-> shown-pdf? count/c)]                      ; how many pages; 0 while it is locked
  [shown-pdf-asks-not (-> shown-pdf? (listof (or/c 'copy 'print)))]      ; what its author asks readers not to do. Copy works all the same (docs/PDF.md, section 3)
  ;; Both wait for the program. A page's text, "" where it has none or cannot be read; and the headings, which may be none.
  [shown-pdf-text (-> shown-pdf? count/c string?)]
  [shown-pdf-text-read (-> shown-pdf? count/c string?)]          ; does not wait: "" too when nobody has asked for it yet
  [shown-pdf-outline (-> shown-pdf? (listof pdf-heading?))]))
;; (pdf-unlock! shown password answer): tries it, and calls answer with #t, with #f for a wrong one, or with why the file cannot be shown.
;; These answer on the window's thread:
;; (shown-pdf-read-page! shown i answer): a page's words, and its links, (listof pdf-link?).
;; (shown-pdf-draw! shown areas drawn): these areas are wanted now, the first most, and none that was asked for before and has not begun. Calls drawn with each and its picture, or #f
;; when it cannot be drawn.
;; For an element of the part's own: (pdf-claim-press! el), (pdf-each-frame! el proc), which gives what stops it, and (pdf-page-semantics ...).

;; ---- reading ----------------------------------------------------------------------------------------

;; sizes: of the pages, #f while it is locked. asks-not: as of the last time it was opened, since the owner's password lifts it. texts: of each page, or #f before it was asked for; any thread may put one there.
(struct shown-pdf (file [sizes #:mutable] [texts #:mutable] [asks-not #:mutable]))
(define home (current-custodian))         ; the program outlives the task that reads the file
(define (opened! s answer)
  (match answer
    [(pdf-opened sizes asks-not) (set-shown-pdf-asks-not! s asks-not) (set-shown-pdf-texts! s (make-vector (vector-length sizes) #f)) (set-shown-pdf-sizes! s sizes) s]
    ['password s]
    [trouble (trouble-words trouble)]))
(define (trouble-words t)
  (case t
    [(damaged) "This file cannot be read. It is damaged, or it is not a PDF file."]
    [(unsupported) "This file is protected or written in a way that Rackmac cannot read."]
    [(too-large) "This file is too large for Rackmac to show."]
    [else "This file cannot be shown. What reads PDF files stopped while it was at it. Rackmac and the file are as they were."]))
(define most-bytes (* 500 1024 1024))
(define read-shown-pdf
  (kernels-own
   (lambda (bytes)
     (define start (pdf-program))
     (cond [(string? start) start]
           [(> (bytes-length bytes) most-bytes) (trouble-words 'too-large)]
           [else (define file (parameterize ([current-custodian home]) (make-pdf-file bytes start)))
                 (define s (opened! (shown-pdf file #f #f '()) (pdf-file-open file)))
                 (when (shown-pdf? s) (hash-set! read-ones bytes (make-ephemeron bytes s)))
                 s]))))
(define read-ones (make-weak-hasheq))
(define (shown-pdf-read bytes) (let ([e (hash-ref read-ones bytes #f)]) (and e (ephemeron-value e))))
(define (shown-pdf-locked? s) (not (shown-pdf-sizes s)))
(define (shown-pdf-count s) (let ([sizes (shown-pdf-sizes s)]) (if sizes (vector-length sizes) 0)))
(define (words-of s i)          ; waits
  (define w (or (pdf-file-words (shown-pdf-file s) i) (pdf-words "" #())))
  (vector-set! (shown-pdf-texts s) i (pdf-words-text w))
  w)
(define shown-pdf-text (kernels-own (lambda (s i) (or (vector-ref (shown-pdf-texts s) i) (pdf-words-text (words-of s i))))))
(define (shown-pdf-text-read s i) (or (vector-ref (shown-pdf-texts s) i) ""))
(define shown-pdf-outline (kernels-own (lambda (s) (if (shown-pdf-locked? s) '() (or (pdf-file-outline (shown-pdf-file s)) '())))))
;; On a thread, since it waits; then is called on the window's.
(define (apart work then) (void (parameterize ([current-custodian home]) (thread (lambda () (define v (work)) (call-soon (lambda () (then v))))))))
;; What the part is told, unless it has ended meanwhile.
(define (tell proc . its) (unless (handed-over-ended? proc) (apply proc its)))
(define (pdf-unlock! s password answer)
  (apart (lambda () (pdf-file-open (shown-pdf-file s) password))
         (lambda (v) (tell answer (cond [(eq? v 'password) #f] [else (let ([now (opened! s v)]) (if (string? now) now #t))])))))

(define (shown-pdf-read-page! s i answer)
  (apart (lambda () (cons (words-of s i) (or (pdf-file-links (shown-pdf-file s) i) '())))
         (lambda (its) (tell answer (car its) (cdr its)))))
;; The picture is made on the file's thread, so that the window's has less to do.
(define (shown-pdf-draw! s areas drawn)
  (pdf-file-draw! (shown-pdf-file s) areas
                  (lambda (a pixels)
                    (define picture (and pixels (pixels->picture (pdf-area-w a) (pdf-area-h a) pixels)))
                    (call-soon (lambda () (tell drawn a picture))))))

;; ---- an element of the part's own -------------------------------------------------------------------

(define pdf-claim-press! claim-press!)
(define pdf-page-semantics semantics)
;; While the element is in a window: proc after each frame. Gives what stops that.
(define (pdf-each-frame! el proc)
  (define root (element-root-of el))
  (define (hook _root) (proc))
  (root-add-frame-hook! root hook)
  (handed (lambda () (root-remove-frame-hook! root hook))))
(provide-handed pdf-unlock! shown-pdf-read-page! shown-pdf-draw! pdf-claim-press! pdf-each-frame! pdf-page-semantics)
