#lang racket/base
;; `(require rackmac/pdf)` in a part with (view elements): a PDF file as pages to look at (docs/PDF.md). Nothing here reads PDF:
;; a program kept apart does (pdf-program.rkt), and its answers come from rackmac-pdf. The PDF part draws the pages.
;;
;; What the part cannot name itself is here: the press of a page, each frame of the window, what a screen reader hears of a page,
;; where the view stood, and a link out of the file, which opens as links do elsewhere and only by the person's click.
(require racket/contract/base racket/match
         (only-in "../rally/rally/element.rkt" claim-press! element-root-of root-add-frame-hook! root-remove-frame-hook! semantics)
         (only-in "../rackmac-elements/handed.rkt" provide-handed) (only-in "../rackmac-kernel/window.rkt" kernels-own)
         "../rackmac-pdf/main.rkt" "../rackmac-pdf/words.rkt" "jumps.rkt" "pdf-place.rkt" "pdf-program.rkt" (only-in "../rackmac-kernel/main.rkt" make-message) (only-in "entries.rkt" document-link) (only-in "links.rkt" follow-target! link-place) (only-in "../rackmac-kernel/main.rkt" current-workspace view-state-scroll) (only-in "workspace.rkt" change-workspace! message-change update-view! view-of)
         (only-in "../rally/rally/main.rkt" call-soon))
(define count/c exact-nonnegative-integer?)
(provide
 shown-pdf? pdf-heading-level pdf-heading-title pdf-heading-page pdf-heading-top
 shown-pdf-file shown-pdf-sizes shown-pdf-texts
 pdf-words? pdf-words-text pdf-link? pdf-link-boxes pdf-link-target
 pdf-file-links pdf-file-draw! pdf-area pdf-area? pdf-area-w pdf-area-h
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
  [shown-pdf-outline (-> shown-pdf? (listof pdf-heading?))]))
;; (pdf-unlock! shown password answer): tries it, and calls answer with #t, with #f for a wrong one, or with why the file cannot be shown.
;; (use-pdf-view! make go zoom copy find next page selected?): the PDF part says how it draws a file. The names below call that.
;; (pdf-view shown #:view view #:on-page (lambda (i) any) #:on-zoom (lambda (zoom) any) #:on-hover (lambda (address-or-#f) any))
;; -> the element, which takes the keyboard. #:view: the view it is in, for a link out of the file. on-page: the page in the middle, from 0.
;; on-hover: where the link goes that is under the pointer, or that the keyboard is at, in words for that one. (pdf-view-go! el page [top]): top in points.
;; (pdf-view-zoom! el to): 'in, 'out, 'width, 'page or a number, 1 for the size on paper. (pdf-view-copy! el) puts the selected words on the clipboard.
;; (pdf-view-find! el words case? tell): marks them everywhere, goes to the first from here on, and calls (tell which how-many done?) as pages are read.
;; Where the pages stand is kept as the view's scroll, (list 'pdf page down zoom): down the page in points, and 'width, 'page or a number.
;; (pdf-view-find-next! el back?).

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
(define shown-pdf-words (kernels-own (lambda (s i) (words-of s i))))
(define shown-pdf-outline (kernels-own (lambda (s) (if (shown-pdf-locked? s) '() (or (pdf-file-outline (shown-pdf-file s)) '())))))
;; On a thread, since it waits; then is called on the window's.
(define (apart work then) (void (parameterize ([current-custodian home]) (thread (lambda () (define v (work)) (call-soon (lambda () (then v))))))))
(define (pdf-unlock! s password answer)
  (apart (lambda () (pdf-file-open (shown-pdf-file s) password))
         (lambda (v) (answer (cond [(eq? v 'password) #f] [else (let ([now (opened! s v)]) (if (string? now) now #t))])))))

;; ---- what the part cannot name ----------------------------------------------------------------------

(define pdf-claim-press! claim-press!)
(define pdf-page-semantics semantics)
;; While the element is in a window: proc after each frame. Gives what stops that.
(define (pdf-each-frame! el proc)
  (define root (element-root-of el))
  (define (hook _root) (proc))
  (root-add-frame-hook! root hook)
  (lambda () (root-remove-frame-hook! root hook)))
;; Where the view was, if that is a place of this file, which may have changed since.
(define (pdf-place-left view pages)
  (define v (view-of (current-workspace) view))
  (match (and v (view-state-scroll v))
    [(and place (list 'pdf (? count/c page) (? count/c _) (or 'width 'page (? rational? _)))) #:when (< page pages) place]
    [_ #f]))
;; Before a link of the file's own is followed, for Go Back.
(define (pdf-leaving! view place)
  (pdf-keep-place! view place)
  (leaving!))
;; Where the pages stand now, which is kept in a moment.
(define (pdf-place-waits! view place) (place-waits! view place))
(define (pdf-keep-place! view place)
  (place-waits! view #f)
  (update-view! view #:scroll place))
;; Only an address of the web or of mail: a file from somebody else says nothing of the person's own files.
;; Many files leave out the https:// before www, and other readers follow such a link.
(define (whole-address address) (if (regexp-match? #rx"^(?i:www[.])" address) (string-append "https://" address) address))
(define (pdf-open-link! view words said)
  (define address (and said (whole-address said)))
  (if (and address (eq? (car (link-place address #f)) 'web))
      (follow-target! view (document-link 0 0 address words))
      (change-workspace! (message-change (make-message "This link asks for something that Rackmac does not do for a PDF file." #:level 'warning)))))

;; ---- the part's view --------------------------------------------------------------------------------

(define drawn #f)                ; the part's procedures, once it has started
(define (need)
  (or drawn (error 'pdf-view "the PDF part has not said how it draws a file")))
(define (use-pdf-view! make go zoom copy find next page selected?)
  (set! drawn (vector make go zoom copy find next page selected?)))
(define pdf-view
  (make-keyword-procedure
   (lambda (ks vs . args) (keyword-apply (vector-ref (need) 0) ks vs args))))
(define (pdf-view-go! el page [top #f]) ((vector-ref (need) 1) el page top))
(define (pdf-view-zoom! el to) ((vector-ref (need) 2) el to))
(define (pdf-view-copy! el) ((vector-ref (need) 3) el))
(define (pdf-view-find! el words case? tell) ((vector-ref (need) 4) el words case? tell))
(define (pdf-view-find-next! el back?) ((vector-ref (need) 5) el back?))
(define (pdf-view-page el) ((vector-ref (need) 6) el))
(define (pdf-view-selected? el) ((vector-ref (need) 7) el))
(provide-handed pdf-unlock! use-pdf-view! pdf-view pdf-view-go! pdf-view-zoom! pdf-view-copy! pdf-view-find! pdf-view-find-next! pdf-view-page pdf-view-selected?
                pdf-claim-press! pdf-each-frame! pdf-page-semantics pdf-place-left pdf-keep-place! pdf-place-waits! pdf-leaving! pdf-open-link! shown-pdf-words pdf-apart)
;; A menu's Copy is Rally's call, not the part's, so the part cannot start the thread that reads the words. This does.
(define pdf-apart apart)
