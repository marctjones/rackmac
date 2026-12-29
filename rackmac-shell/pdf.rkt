#lang racket/base
;; `(require rackmac/pdf)` in a part with (view elements): what is in a PDF file (docs/PDF.md). Nothing here reads PDF: a program kept apart does (pdf-program.rkt), and its
;; answers come from rackmac-pdf. The PDF part draws the pages, follows links and keeps the place, as every part does (a document-pane, entries.rkt).
;;
;; Everything that waits for that program is here, and three things about an element that a part has no name of Rally's for: the press of a page, each frame of the window, and
;; what a screen reader hears of a page and does in it.
(require racket/contract/base racket/match racket/string
         (only-in "../rally/rally/draw.rkt" picture? pixels->picture) (only-in "../rally/rally/main.rkt" signal? call-soon)
         (only-in "../rally/rally/element.rkt" claim-press! element-root-of rect root-add-frame-hook! root-remove-frame-hook! semantics text-content text-run)
         (only-in "../rackmac-elements/handed.rkt" handed provide-handed) (only-in "../rackmac-kernel/window.rkt" handed-over-ended? kernels-own)
         (only-in "commands.rkt" said-author) "derive-again.rkt" "late.rkt" "pdf-place.rkt" "pdf-program.rkt" (only-in "restrictions.rkt" follows-restrictions?) (only-in "settings.rkt" setting-signal))
(require-late "../rackmac-pdf/main.rkt"
              make-pdf-file pdf-area pdf-area-h pdf-area-w pdf-area? pdf-changed? pdf-changed-pages pdf-changed-signatures pdf-file-change pdf-file-draw! pdf-file-links pdf-file-marks pdf-file-open pdf-file-outline
              pdf-file-picture pdf-file-save pdf-file-unrestricted pdf-file-words pdf-heading-level pdf-heading-page pdf-heading-title pdf-heading-top pdf-heading? pdf-link-boxes pdf-link-target pdf-link?
              pdf-mark-author pdf-mark-boxes pdf-mark-kind pdf-mark-name pdf-mark-reply-to pdf-mark-text pdf-opened? pdf-opened-asks-not pdf-opened-changes pdf-opened-labels pdf-opened-sizes pdf-opened-turns? pdf-opened-unrestrict?
              pdf-saved-bytes pdf-saved-old-content? pdf-saved-signatures pdf-saved? pdf-words
              pdf-words-places pdf-words-text pdf-words?)
(require-late "../rackmac-pdf/words.rkt" words-at? words-boxes words-find words-line-at words-place-at words-word-at)
(define count/c exact-nonnegative-integer?)
(provide
 said-author
 shown-pdf? pdf-heading-level pdf-heading-title pdf-heading-page pdf-heading-top
 pdf-mark-name pdf-mark-kind pdf-mark-boxes pdf-mark-text pdf-mark-author pdf-mark-reply-to
 pdf-words? pdf-words-text pdf-link? pdf-link-boxes pdf-link-target
 pdf-area pdf-area?
 words-place-at words-at? words-boxes words-word-at words-line-at words-find
 units-a-point smallest-zoom largest-zoom pages-placed? pages-placed-sizes pages-placed-zoom pages-placed-tops pages-placed-width pages-placed-height
 place-pages page-width page-height page-at pages-between fitting-zoom next-zoom offset-after tiles-between
 (contract-out
  ;; It takes its time: for a derived. A string says why the file cannot be shown.
  [read-shown-pdf (-> bytes? (or/c string? shown-pdf?))]
  ;; What can be done to this file: some of highlight and note. Whoever can do either can change and remove a mark too.
  [shown-pdf-changes (-> shown-pdf? (listof symbol?))]
  ;; It takes its time: for a derived. The file is shown with these changes, as rackmac-pdf has them, and no others; '() is the file as it was read. #f while it is locked.
  [shown-pdf-with (-> shown-pdf? list? (or/c #f pdf-state?))]
  ;; number: another one each time that something else shows. signatures: what a save would do to those in the file. old-content?: what was removed can still be read in what was
  ;; written last. trouble: why these changes do not show, in words for the person, or #f.
  [struct pdf-state ([number count/c] [signatures (or/c 'none 'kept 'broken)] [old-content? boolean?] [trouble (or/c #f string?)])]
  [shown-pdf-revision (-> shown-pdf? count/c count/c)]           ; of a page: another number once it shows something else
  [shown-pdf-as-filed (-> shown-pdf? count/c list? list?)]       ; a box on the page as it is turned here, in the places of the page as the file has it
  ;; It takes its time: for an encode. The file with its changes; or why it cannot be written.
  [write-changed-pdf (-> bytes? list? (or/c string? bytes?))]
  ;; It takes its time: for start-work. A page's words and its marks, both where the file has them, whatever turn it is shown with.
  [shown-pdf-page-filed (-> shown-pdf? count/c (list/c (or/c #f pdf-words?) list?))]
  ;; Whether a copy without the author's restrictions can be written. / It takes its time: that copy, with the changes, and whether the file was signed, which the copy no longer is;
  ;; or why there is none.
  [shown-pdf-unrestrict? (-> shown-pdf? boolean?)]
  [unrestricted-pdf (-> bytes? list? (or/c string? (list/c bytes? boolean?)))]
  [time-now (-> string?)]                                        ; as a change has it, in UTC
  [shown-pdf-read (-> bytes? (or/c #f shown-pdf?))]             ; what that gave for these very bytes, while somebody has them
  [shown-pdf-locked? (-> shown-pdf? boolean?)]                  ; it has a password, which nobody gave yet
  [shown-pdf-count (-> shown-pdf? count/c)]                      ; how many pages; 0 while it is locked
  [shown-pdf-sizes (-> shown-pdf? (or/c #f vector?))]            ; of the pages, as they are turned now; #f while it is locked
  ;; What the person turned: page -> 90, 180 or 270 degrees clockwise. The same table until one is turned again. The file does not change, and nothing keeps it when the file is closed.
  [shown-pdf-turns (-> shown-pdf? hash?)]
  [shown-pdf-turn! (-> shown-pdf? count/c (or/c 90 -90) boolean?)]                ; #f: what reads the file cannot do it
  [shown-pdf-down (-> shown-pdf? count/c (or/c #f real?) real?)]                 ; how far down the page that is, as it is turned: links and headings do not know of it
  ;; Pages have the names that the file gives, such as iv, or their numbers from 1.
  [shown-pdf-page-name (-> shown-pdf? count/c string?)]
  [shown-pdf-page-words (-> shown-pdf? count/c string?)]                         ; Page 4 of 12, or Page iv, 4 of 12
  [shown-pdf-page-named (-> shown-pdf? string? (or/c #f count/c))]               ; its name, or its number where no page has that for a name
  [shown-pdf-picture (-> shown-pdf? pdf-area? (or/c #f picture?))]               ; waits. For paper
  [shown-pdf-asks-not (-> shown-pdf? (listof (or/c 'copy 'print 'annotate 'fill 'arrange)))]      ; what its author asks readers not to do. All of it works all the same (docs/PDF.md, section 3)
  ;; Whether that is not to be done here, since the person has the setting on that follows it. / A signal: whether it is on.
  [shown-pdf-refuses? (-> shown-pdf? (or/c 'copy 'print 'annotate 'fill 'arrange) boolean?)]
  [follows-authors signal?]
  [shown-pdf-password? (-> shown-pdf? boolean?)]                 ; whether it was opened with a password
  ;; Both wait for the program. A page's text, "" where it has none or cannot be read; and the headings, which may be none.
  [shown-pdf-text (-> shown-pdf? count/c string?)]
  [shown-pdf-text-read (-> shown-pdf? count/c string?)]          ; does not wait: "" too when nobody has asked for it yet
  [shown-pdf-outline (-> shown-pdf? (listof pdf-heading?))]))
;; (pdf-unlock! shown password answer): tries it, and calls answer with #t, with #f for a wrong one, or with why the file cannot be shown.
;; These answer on the window's thread:
;; (shown-pdf-read-page! shown i turn answer): a page's words, its links, (listof pdf-link?), and its marks, (listof pdf-mark?), where they are when it is turned so.
;; (shown-pdf-draw! shown areas drawn): these areas are wanted now, the first most, and none that was asked for before and has not begun. Calls drawn with each and its picture, or #f
;; when it cannot be drawn.
;; For an element of the part's own: (pdf-claim-press! el), (pdf-each-frame! el proc), which gives what stops it, (pdf-page-semantics ...), and
;; (pdf-page-text words from to), (pdf-page-text-bounds words by), by: units to a point, for its #:text-runs and #:text-bounds.

;; ---- reading ----------------------------------------------------------------------------------------

;; sizes: of the pages as the file has them, #f while it is locked. asks-not: as of the last time it was opened, since the owner's password lifts it. texts: of each page, or #f before it was asked for; any thread may put one there.
;; changes: what can be done to it. now: the changes that it shows. revisions: page -> how often it changed. written: (cons changes pdf-saved) of what was written last, or #f. one-at-a-time: for who gives it other changes.
(struct shown-pdf (file [changes #:mutable] [now #:mutable] [revisions #:mutable] [state #:mutable] [written #:mutable] one-at-a-time [own-sizes #:mutable] [texts #:mutable] [asks-not #:mutable] [labels #:mutable] [turns? #:mutable] [turns #:mutable] [password? #:mutable] [unrestrict? #:mutable]))
(define home (current-custodian))         ; the program outlives the task that reads the file
(define (opened! s answer)
  (match answer
    [(? pdf-opened?)
     (define sizes (pdf-opened-sizes answer))
     (set-shown-pdf-changes! s (pdf-opened-changes answer))
     (set-shown-pdf-unrestrict?! s (pdf-opened-unrestrict? answer))
     (set-shown-pdf-asks-not! s (pdf-opened-asks-not answer))
     (set-shown-pdf-labels! s (pdf-opened-labels answer))
     (set-shown-pdf-turns?! s (pdf-opened-turns? answer))
     (set-shown-pdf-texts! s (make-vector (vector-length sizes) #f))
     (set-shown-pdf-own-sizes! s sizes)
     s]
    ['password (set-shown-pdf-password?! s #t) s]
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
     (cond [(shown-pdf-read bytes)]
           [(string? start) start]
           [(> (bytes-length bytes) most-bytes) (trouble-words 'too-large)]
           [else (define file (parameterize ([current-custodian home]) (make-pdf-file bytes start)))
                 (define s (opened! (shown-pdf file '() '() (hasheqv) (pdf-state 0 'none #f #f) #f (make-semaphore 1) #f #f '() #f #f (hasheqv) #f #f) (pdf-file-open file)))
                 (when (shown-pdf? s) (hash-set! read-ones bytes (make-ephemeron bytes s)))
                 s]))))
(define read-ones (make-weak-hasheq))
(define (shown-pdf-read bytes) (let ([e (hash-ref read-ones bytes #f)]) (and e (ephemeron-value e))))
(define (shown-pdf-locked? s) (not (shown-pdf-own-sizes s)))
(define (shown-pdf-count s) (let ([sizes (shown-pdf-own-sizes s)]) (if sizes (vector-length sizes) 0)))

(define (shown-pdf-sizes s)
  (define own (shown-pdf-own-sizes s))
  (define turns (shown-pdf-turns s))
  (if (or (not own) (hash-empty? turns))
      own
      (for/vector #:length (vector-length own) ([size (in-vector own)] [i (in-naturals)])
        (if (memv (hash-ref turns i 0) '(90 270)) (cons (cdr size) (car size)) size))))
(define (shown-pdf-turn! s i by)
  (define to (modulo (+ (hash-ref (shown-pdf-turns s) i 0) by) 360))
  (and (shown-pdf-turns? s) (< i (shown-pdf-count s))
       (begin (set-shown-pdf-turns! s (if (zero? to) (hash-remove (shown-pdf-turns s) i) (hash-set (shown-pdf-turns s) i to))) #t)))
(define (shown-pdf-down s i top) (if (and top (not (hash-has-key? (shown-pdf-turns s) i))) top 0))

(define (shown-pdf-page-name s i)
  (define label (let ([all (shown-pdf-labels s)]) (if all (vector-ref all i) "")))
  (if (string=? label "") (number->string (add1 i)) label))
(define (shown-pdf-page-words s i)
  (define-values (name number) (values (shown-pdf-page-name s i) (number->string (add1 i))))
  (if (string=? name number)
      (format "Page ~a of ~a" number (shown-pdf-count s))
      (format "Page ~a, ~a of ~a" name number (shown-pdf-count s))))
(define (shown-pdf-page-named s words)
  (define said (string-trim words))
  (define (first-with same?) (for/first ([i (in-range (shown-pdf-count s))] #:when (same? (shown-pdf-page-name s i) said)) i))
  (define number (and (regexp-match? #px"^[0-9]{1,9}$" said) (string->number said)))
  (or (first-with string=?) (first-with string-ci=?) (and number (<= 1 number (shown-pdf-count s)) (sub1 number))))
(define (shown-pdf-picture s a) (as-picture a (pdf-file-picture (shown-pdf-file s) a)))
(define (as-picture a pixels) (and pixels (pixels->picture (pdf-area-w a) (pdf-area-h a) pixels)))

(define (words-of s i [turn 0])          ; waits
  (define w (or (pdf-file-words (shown-pdf-file s) i turn) (pdf-words "" #())))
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

(define shown-pdf-page-filed
  (kernels-own (lambda (s i) (list (words-of s i 0) (or (pdf-file-marks (shown-pdf-file s) i 0) '())))))
(define (shown-pdf-read-page! s i turn answer)
  (apart (lambda () (list (words-of s i turn) (or (pdf-file-links (shown-pdf-file s) i turn) '()) (or (pdf-file-marks (shown-pdf-file s) i turn) '())))
         (lambda (its) (apply tell answer its))))
;; The picture is made on the file's thread, so that the window's has less to do.
(define (shown-pdf-draw! s areas drawn)
  (pdf-file-draw! (shown-pdf-file s) areas
                  (lambda (a pixels)
                    (define picture (as-picture a pixels))
                    (call-soon (lambda () (tell drawn a picture))))))

(define shown-pdf-refuses? (kernels-own (lambda (s what) (and (memq what (shown-pdf-asks-not s)) (follows-restrictions?) #t))))
(define follows-authors (setting-signal 'documents.follow-restrictions))

;; ---- changes ----------------------------------------------------------------------------------------

(struct pdf-state (number signatures old-content? trouble) #:transparent)
(define shown-pdf-with
  (kernels-own
   (lambda (s changes) (call-with-semaphore (shown-pdf-one-at-a-time s) (lambda () (show-with! s changes))))))
(define (show-with! s changes)
  (define was (shown-pdf-state s))
  (define (now! #:signatures [signatures (pdf-state-signatures was)] #:trouble [trouble #f] #:more [more 0])
    (define saved (shown-pdf-written s))
    (set-shown-pdf-state! s (pdf-state (+ (pdf-state-number was) more) signatures (and saved (equal? (car saved) changes) (pdf-saved-old-content? (cdr saved))) trouble))
    (shown-pdf-state s))
  (cond
    [(shown-pdf-locked? s) #f]
    [(equal? changes (shown-pdf-now s)) (now!)]
    [else
     (define made (pdf-file-change (shown-pdf-file s) changes))
     (cond
       [(pdf-changed? made)
        (define pages (pdf-changed-pages made))
        (set-shown-pdf-now! s changes)
        (set-shown-pdf-revisions! s (for/fold ([all (shown-pdf-revisions s)]) ([i (or pages (in-range (shown-pdf-count s)))]) (hash-update all i add1 0)))
        (now! #:signatures (if (null? changes) 'none (pdf-changed-signatures made)) #:more 1)]
       [else (now! #:trouble "The last change to this file could not be made. Undo takes it back.")])]))
(define (shown-pdf-revision s i) (hash-ref (shown-pdf-revisions s) i 0))
(define (shown-pdf-as-filed s i box)
  (match-define (cons w h) (vector-ref (shown-pdf-own-sizes s) i))
  (match-define (list left top right bottom) box)
  (case (hash-ref (shown-pdf-turns s) i 0)
    [(0) box] [(90) (list top (- h right) bottom (- h left))] [(180) (list (- w right) (- h bottom) (- w left) (- h top))] [(270) (list (- w bottom) left (- w top) right)]))

;; What was written last is kept: Save comes after the copy of the unsaved work, which is the same.
(define write-changed-pdf
  (kernels-own
   (lambda (bytes changes)
     (define s (if (null? changes) #f (read-shown-pdf bytes)))
     (define last (and (shown-pdf? s) (shown-pdf-written s)))
     (cond [(not s) bytes]
           [(string? s) s]
           [(and last (equal? (car last) changes)) (pdf-saved-bytes (cdr last))]
           [else
            (match (pdf-file-save (shown-pdf-file s) changes)
              [(? pdf-saved? saved) (set-shown-pdf-written! s (cons changes saved)) (derive-again! 'pdf-state) (pdf-saved-bytes saved)]
              ['too-large "This file is too large for Rackmac to save with its changes. The file on the disk is as it was."]
              [_ "The changes to this file could not be written. The file on the disk is as it was."])]))))
(define unrestricted-pdf
  (kernels-own
   (lambda (bytes changes)
     (define s (read-shown-pdf bytes))
     (cond [(string? s) s]
           [else
            (match (pdf-file-unrestricted (shown-pdf-file s) changes)
              [(? pdf-saved? saved) (list (pdf-saved-bytes saved) (eq? (pdf-saved-signatures saved) 'broken))]
              ['too-large "This file is too large for Rackmac to write a copy of it. The file is as it was."]
              [_ "The copy without the restrictions could not be written. The file is as it was."])]))))
(define (time-now)
  (define d (seconds->date (current-seconds) #f))
  (define (two n) (if (< n 10) (format "0~a" n) (number->string n)))
  (string->immutable-string (format "~a-~a-~aT~a:~a:~aZ" (date-year d) (two (date-month d)) (two (date-day d)) (two (date-hour d)) (two (date-minute d)) (two (date-second d)))))

;; ---- an element of the part's own -------------------------------------------------------------------

(define pdf-claim-press! claim-press!)
(define pdf-page-semantics semantics)
;; While the element is in a window: proc after each frame. Gives what stops that.
(define (pdf-each-frame! el proc)
  (define root (element-root-of el))
  (define (hook _root) (proc))
  (root-add-frame-hook! root hook)
  (handed (lambda () (root-remove-frame-hook! root hook))))
;; Each line of the page is a run. What is selected goes from one letter to before another.
(define (pdf-page-text words from to)
  (define text (pdf-words-text words))
  (define runs
    (let loop ([at 0] [lines (string-split text "\n" #:trim? #f)])
      (if (null? lines)
          '()
          (cons (text-run at (car lines) #f) (loop (+ at (string-length (car lines)) 1) (cdr lines))))))
  (define (held i) (max 0 (min i (string-length text))))
  (text-content runs (held from) (held to) (string-length text)))
(define ((pdf-page-text-bounds words by) from to)
  (define n (string-length (pdf-words-text words)))
  (define (scaled left top right bottom) (rect (* by left) (* by top) (* by (- right left)) (* by (- bottom top))))
  (cond [(< from to) (for/list ([b (in-list (words-boxes words from (min to n)))]) (apply scaled b))]
        [(zero? n) '()]
        [else      ; the caret: before a letter, or after the last
         (match-define (list left top right bottom) (for/list ([side 4]) (vector-ref (pdf-words-places words) (+ (* 4 (min from (sub1 n))) side))))
         (define x (if (< from n) left right))
         (list (scaled x top x bottom))]))
(provide pdf-page-text pdf-page-text-bounds)
(provide-handed pdf-unlock! shown-pdf-read-page! shown-pdf-draw! pdf-claim-press! pdf-each-frame! pdf-page-semantics)
