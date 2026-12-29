#lang racket/base
;; Print, and Export as PDF (rackmac #777, #902): the pages of a text, which are the same for both. They are Rally's own pages, laid out anew for paper: in the light look, in letters
;; for paper, and without what is only for the screen, such as the numbers of the lines and the mark of the caret's line. The person's text size is for the screen too.
;;
;; There are two sorts of text here. The sizes of a note are multiples of the letters', so it is laid out in points. A word processor's document says its own sizes, which are shown
;; at 96 pixels to the inch: it is laid out in those pixels, as in the window, and drawn at the paper's true size, so that lines and pages end where the window has them. Its
;; paper, margins, headers and footers are its own (paper.rkt).
;;
;; Laying out is done on the window's thread, as all that has to do with elements. So Rally makes the pages a few milliseconds at a time, with a turn of the window between two of
;; them, and Stop ends it there. Each section of a word processor's document is a text by itself.
(require racket/contract/base racket/list racket/match racket/string
         (only-in "../rally/rally/main.rkt" call-soon system-theme theme-font)
         (only-in "../rally/rally/print.rkt" pages->pdf paginate-text-soon print-page-height print-page-width print-page? print-pages!)
         (only-in "../rally/rally/system.rkt" make-system-look)
         (only-in "../rally/rally/draw.rkt" font-size font-with)
         (only-in "../rally/rally/element.rkt" current-invoker invocation-element invocation-kind invocation-name style-rule theme-refine)
         (only-in "../rally/rally/editor.rkt" changes changes-apply decoration-set decoration-set-map decoration-set? make-editor-state page-setup paginate-text style-range text-style)
         (only-in "../rally/rally/text.rkt" property-set-map)
         "../rackmac-kernel/main.rkt"
         (only-in "../rackmac-kernel/part/text.rkt" document-properties document-text rope-length [document? text?])
         "decorations.rkt" "derived.rkt" "entries.rkt" "exporting.rkt" "late.rkt" "look.rkt" "menus.rkt" "on-paper.rkt" "paper.rkt" "settings.rkt" (only-in "pdf.rkt" shown-pdf-refuses? shown-pdf? shown-pdf-locked?) (only-in "registry-changes.rkt" chain-at) (only-in "slides-read.rkt" slides-read? slides-read-slides) (only-in "stop.rkt" also-stops!) (only-in "to-read.rkt" format-to-read-name texts-to-read) (only-in "window.rkt" open-shell!) "workspace.rkt")
(require-late "slides-paper.rkt" slides-on-paper)
(require-late "pdf-paper.rkt" most-pdf-pages pdf-on-paper pdf-pages-named)
(provide print-document export-as-pdf
         (contract-out
          [prints? (-> context? boolean?)]
          [pages-of (-> document-record? workspace? view-id? (-> (listof print-page?) any) (-> exn:fail? any) (-> any))]))      ; for the window's thread. Gives what stops it: then neither is called

;; A presentation, whose pages are its slides (slides-paper.rkt), and a note that makes slides. The kind of entry is in derived.rkt.
(define (slides-of ctx)
  (define record (context-record ctx))
  (define all (if (and record (context-view ctx)) (resolve-every 'paper-slides (chain-at (context-workspace ctx) (context-view ctx))) '()))
  (define its (and (pair? all) ((entry-value (car all)) record)))
  (and (slides-read? its) (positive? (vector-length (slides-read-slides its))) its))
;; Of a text, Print and Export as PDF are about its words.
(define (as-slides ctx) (and (not (text? (document-record-value (context-record ctx)))) (slides-of ctx)))

(define (prints? ctx)
  (define record (context-record ctx))
  (or (prints-text? ctx) (and record (as-slides ctx) #t)))
(define (prints-text? ctx)
  (define record (context-record ctx))
  (and (context-view ctx) record (or (memq (document-record-kind record) '(text code markdown)) (own-sizes? record (context-workspace ctx) (context-view ctx))) (text? (document-record-value record)) #t))

(define-values (letters-size code-size) (values 11 9))      ; in points
(define usual-size (font-size (theme-font (system-theme (make-system-look)))))
;; Everything in a page follows the size of the theme's letters.
(define (light text-scale) (system-theme (make-system-look #:scheme 'light #:text-scale text-scale)))
(define paper-theme (light (/ letters-size usual-size)))
(define margin 64)

;; Of the word processor's sort: one that has paper of its own, or that only shows as such a document does.
(define shown-as-word (cons 'docling (map format-to-read-name texts-to-read)))
(define (own-sizes? record w view) (and (or (memq (document-record-kind record) shown-as-word) (paper-of record w view)) #t))
(define word-theme (theme-refine (light 1) 'text-view (list (style-rule #:part 'table-line 'border 'text))))      ; as the window has them on pages (look.rkt)
(define word-font (theme-font word-theme))
(define usual-margin 72)        ; for one that does not say

;; done: is given the pages, or failed what went wrong. It ends before that: how the text looks is worked out first, and what is in it, such as a picture, is read.
(define (pages-of record w view done failed)
  (define going? #t)
  (define stop-paging! void)      ; Rally's, for the text whose pages are being made
  (define (stop!) (set! going? #f) (stop-paging!))
  ;; What goes wrong ends all of it.
  (define (guarded work) (with-handlers ([exn:fail? (lambda (e) (when going? (stop!) (failed e)))]) (work)))
  ;; After a turn of the window.
  (define (next work) (void (call-soon (lambda () (when going? (guarded work))))))
  ;; paging: is given what takes the pages, and begins to make them. Rally queues each piece of that work from the one before it, so the invoker that is set here has all of them:
  ;; each is laid out for the paper, and the window's own work between them is not. then: is given the pages after a turn of the window, when that is over.
  (define (paginated paper paging then)
    (define usual (current-invoker))
    (define (on-paper thunk default i)
      (if (and (eq? (invocation-kind i) 'callback) (not (invocation-name i)) (not (invocation-element i)))
          (guarded (lambda () (call-on-paper paper thunk)))
          (usual thunk default i)))
    (set! stop-paging!
          (parameterize ([current-invoker on-paper])
            (paging (lambda (pages) (parameterize ([current-invoker usual]) (next (lambda () (then pages)))))))))
  (with-derived-for-paper! record w
    (lambda (record)
      (next (lambda () (lay-out record (struct-copy workspace w [documents (hash-set (workspace-documents w) (document-record-ref record) record)]) view next paginated done)))))
  stop!)
(define (lay-out record w view next paginated done)
  (define value (document-record-value record))
  (define word? (own-sizes? record w view))
  (define fixed? (and (not word?) (setting-in-view 'editor.fixed-width w view)))
  (define spacing (if word? 1 (setting-in-view 'editor.line-spacing w view)))
  (define letters (if word? (text-style #:size (paper-text-size word-font)) (text-style #:family (and fixed? 'code))))
  (define paper (make-paper view w (text-look 1 letters #t spacing #f)))
  (define looks (decorations-for record w view #:pages? word?))
  (define (again)
    (define (made pages) (unless (find-answers! paper (lambda () (next again))) (done pages)))
    (define (on-paper paging then) (paginated paper paging then))
    (if word?
        (word-pages value looks (paper-of record w view) (sections-for record w view) (notes-for record w view) (paragraph-space-in record w view) (edge-looks-for record w view) (feet-for record w view) on-paper made)
        (on-paper
         (lambda (take)
           (paginate-text-soon (make-editor-state (document-text value) #:properties (document-properties value))
                               (page-setup #:margins margin #:footer numbered) take
                               #:font (and fixed? (font-with (theme-font paper-theme) #:size code-size #:family 'monospace))
                               #:line-spacing spacing #:decorations looks #:theme paper-theme))
         made)))
  (again))

(define (numbered n count) (and (> count 1) (number->string n)))

;; ---- a word processor's document ------------------------------------------------------------------------

;; Each section is a text by itself here, unlike in the window: one that starts on an odd page can need an empty page before it, which counts in the numbers after it, and Rally has none.
;; Footnotes are at the foot of their pages (paper.rkt), and what is in `notes`, such as endnotes, is after the text.
;; on-paper: has the pages of one text made, and gives them on. made: is given all of them.
(define (word-pages value looks look sections notes paragraph-space edge-looks feet on-paper made)
  (define-values (foot separator) (foot-of feet edge-looks))
  (define end (rope-length (document-text value)))
  (define all (if (pair? sections) sections (list (paper-section 0 end 'next #f look))))
  (define texts
    (for/list ([s (in-list all)] [last? (in-list (append (map (lambda (_) #f) (rest all)) '(#t)))])
      (text-part value looks (paper-section-from s) (paper-section-to s) (if last? notes '()))))
  (define (lay-out-section s t number count then)
    (define look (paper-section-look s))
    (define-values (state its-looks) (apply values t))
    (on-paper
     (lambda (take)
       (paginate-text-soon state
                           (if look (setup-of (struct-copy paper-look look [first-number number] [sections (hash)]) word-font #:print? #t #:count count #:looks edge-looks #:feet feet) (page-setup #:scale 4/3 #:margins usual-margin #:footer numbered #:foot foot #:foot-separator separator))
                           take
                           #:font (font-with word-font #:size (* (font-size word-font) (paper-text-size word-font)))
                           #:line-spacing (if look (paper-look-line-spacing look) 1) #:paragraph-space paragraph-space #:decorations its-looks #:theme word-theme))
     then))
  (define (lay-out left number done)      ; done: a laid for each section so far, the last first
    (match left
      ['() (finish (reverse done))]
      [(cons (cons s t) others)
       (define from (or (paper-section-number s) number))
       ;; an empty page, where the number asks for one
       (define skip (if (and (not (paper-section-number s)) (or (and (eq? (paper-section-start s) 'even) (odd? from)) (and (eq? (paper-section-start s) 'odd) (even? from)))) 1 0))
       (lay-out-section s t (+ from skip) #f
         (lambda (its)
           (define (with-count count then)
             (define (all pages) (then (if (= skip 1) (cons (empty-like (first its)) pages) pages)))
             (if (says-count? (paper-section-look s)) (lay-out-section s t (+ from skip) count all) (all its)))
           (lay-out others (+ from skip (length its)) (cons (laid (+ skip (length its)) with-count) done))))]))
  (define (finish all)
    (define count (for/sum ([l (in-list all)]) (laid-length l)))
    (let each ([left all] [pages '()])       ; the last first
      (if (null? left)
          (made (append* (reverse pages)))
          ((laid-pages (first left)) count (lambda (its) (each (rest left) (cons its pages)))))))
  (define (says-count? look)
    (and look (pair? (rest all)) (for*/or ([e (in-list (paper-look-edges look))] [n (in-list (page-edge-numbers e))]) (eq? (third n) 'pages))))
  (lay-out (map cons all texts) 1 '()))
(struct laid (length pages))     ; of a section: how many pages, and what gives them on for how many there are of all
(define (empty-like page)
  (define-values (w h) (values (print-page-width page) (print-page-height page)))
  (first (paginate-text (make-editor-state "") (page-setup #:paper (cons w h) #:margins 0) #:theme word-theme)))

;; from..to of a document and its decorations, as (list editor-state decorations), with the notes after it.
(define small 10/13)
(define (text-part value looks from to notes)
  (define text (document-text value))
  (define whole (rope-length text))
  (define after
    (if (null? notes) "" (string-append* "\n" (for/list ([n (in-list notes)]) (string-append (car n) "\u2002" (string-normalize-spaces (cdr n)) "\n")))))
  (cond
    [(and (= from 0) (= to whole) (string=? after "")) (list (make-editor-state text #:properties (document-properties value)) looks)]
    [else
     (define edits (append (if (> from 0) (list (list 0 from "")) '()) (if (or (< to whole) (not (string=? after ""))) (list (list to whole after)) '())))
     (define its (changes whole edits))
     (define at (- to from))
     (list (make-editor-state (changes-apply its text) #:properties (property-set-map (document-properties value) its))
           (append (for/list ([l (in-list looks)]) (if (decoration-set? l) (decoration-set-map l its) l))
                   (if (string=? after "") '() (list (decoration-set (list (style-range at (+ at (string-length after)) (text-style #:size small))))))))]))

;; What a person asked for with ctx is made of the text as it was then. making: pages -> any, on the window's thread. Of a long text the person is told before and after, and Stop
;; ends it. Another one that is asked for meanwhile takes its place.
(define long-text 50000)           ; letters: about 20 pages
(define at-work #f)                ; the name of the document and what stops it; only the window's thread uses it
(define (with-pages ctx making)
  (define-values (record w view) (values (context-record ctx) (context-workspace ctx) (context-view ctx)))
  (define slides (as-slides ctx))
  (if slides (with-slides ctx slides making) (with-text-pages record w view making)))
(define (with-slides ctx slides making)
  (define record (context-record ctx))
  (start-making! (title-of record) (> (vector-length (slides-read-slides slides)) 20)
                 (lambda (done failed) (slides-on-paper slides done failed))
                 (lambda (pages) (making record pages))))
(define (with-text-pages record w view making)
  (start-making! (title-of record) (> (rope-length (document-text (document-record-value record))) long-text)
                 (lambda (done failed) (pages-of record w view done failed))
                 (lambda (pages) (making record pages))))
;; work: is given what takes the pages, or #f when they are not wanted any more, and what takes an error. It gives what stops it.
(define (start-making! name long? work making)
  (call-soon
   (lambda ()
     (when at-work ((cdr at-work)))
     (when long? (tell-export! (format "Making the pages of \u201C~a\u201D\u2026" name) #:level 'info))
     (define stop
       (work (lambda (pages)
               (set! at-work #f)
               (when (and long? pages) (tell-export! (format "The ~a pages of \u201C~a\u201D are made." (length pages) name) #:level 'info))
               (when pages (making pages)))
             (lambda (e)
               (set! at-work #f)
               (tell-export! (format "The pages of \u201C~a\u201D could not be made. ~a" name (exn-message e))))))
     (set! at-work (cons name stop)))))
(also-stops! (lambda ()
               (when at-work
                 (match-define (cons name stop) at-work)
                 (set! at-work #f)
                 (stop)
                 (tell-export! (format "Stopped. The pages of \u201C~a\u201D were not made." name) #:level 'info))))

(define (notes-after? record ctx)
  (define-values (w view) (values (context-workspace ctx) (context-view ctx)))
  (and (not (as-slides ctx)) (own-sizes? record w view) (pair? (notes-for record w view))))

(define-command (export-as-pdf)
  #:title "Export as P&DF\u2026" #:help "Saves the document as a PDF file, which looks the same on every computer." #:repeatable? #f #:applies prints?
  (let ([record (context-record ctx)])
    (call-soon
     (lambda ()
       (choose-export! record "PDF" ".pdf"
         (lambda (path)
           (with-pages ctx
             (lambda (record pages)
               (write-export! path "PDF" (pages->pdf pages #:title (title-of record))
                              (string-append (if (null? (cdr pages)) ", with one page" (format ", with ~a pages" (length pages)))
                                             (if (notes-after? record ctx) ". Its endnotes are after the text" "")))))))))))

;; Of a note that makes slides.
(define (note-slides-in ctx) (and (context-record ctx) (text? (document-record-value (context-record ctx))) (slides-of ctx)))
(define-command (export-slides-as-pdf)
  #:title "Export S&lides as PDF\u2026" #:help "Saves the slides that this note makes as a PDF file, a page for each." #:repeatable? #f #:applies (lambda (ctx) (and (note-slides-in ctx) #t))
  (let ([record (context-record ctx)] [slides (note-slides-in ctx)])
    (call-soon
     (lambda ()
       (choose-export! record "PDF" ".pdf"
         (lambda (path)
           (with-slides ctx slides
             (lambda (record pages)
               (write-export! path "PDF" (pages->pdf pages #:title (title-of record)) (if (null? (cdr pages)) ", with one slide" (format ", with ~a slides" (length pages))))))))))))
(define-command (print-slides)
  #:title "Print Sl&ides\u2026" #:help "Prints the slides that this note makes, one to a page." #:repeatable? #f #:applies (lambda (ctx) (and (note-slides-in ctx) #t))
  (with-slides ctx (note-slides-in ctx) (lambda (record pages) (void (to-printer! record pages "Choose Export Slides as PDF, and print that file.")))))
(for ([command (in-list '(export-slides-as-pdf print-slides))] [order (in-list '(12 22))])
  (void (register! 'menu-item command (menu-item command 'file 40 order) #:scope (in-kind 'markdown))))

(define-command (print-document)
  #:title "&Print\u2026" #:help "Prints the document. The system's own dialog has the printers, the copies and the pages." #:repeatable? #f #:applies (lambda (ctx) (or (prints? ctx) (and (pdf-in ctx) #t)))
  (define s (pdf-in ctx))
  (if s
      (print-pdf! ctx s #f)
      (with-pages ctx
        (lambda (record pages)
          (when (and (to-printer! record pages "Choose Export as PDF, and print that file.") (notes-after? record ctx))
            (tell-export! "On paper the endnotes are after the text." #:level 'info))))))
(define (to-printer! record pages instead #:on-progress [on-progress void] #:then [then void])
  (or (print-pages! (open-shell!) pages #:title (title-of record) #:on-progress on-progress #:then then)
      (begin (tell-export! (string-append "This system has no print dialog for Rackmac. " instead)) #f)))

;; ---- a PDF file (pdf-paper.rkt) ---------------------------------------------------------------------------

(define (pdf-in ctx)
  (define record (context-record ctx))
  (define s (and record (eq? (document-record-kind record) 'pdf) (hash-ref (document-record-derived record) 'pdf #f)))
  (and (shown-pdf? s) (not (shown-pdf-locked? s)) s))
;; words: which pages, as the person writes them, or #f for all.
(define (print-pdf! ctx s words)
  (define record (context-record ctx))
  (define pages (pdf-pages-named s words))
  (cond
    [(shown-pdf-refuses? s 'print) (raise-user-error "The author of this file asks readers not to print it, and Rackmac follows that, as you chose in Settings.")]
    [(null? pages) (raise-user-error (format "This file has no pages \u201C~a\u201D. Write them as 3, or 12-40, or 1, 4-6." words))]
    [else (start-making! (title-of record) (> (length pages) 3) (lambda (done failed) (print-pictures! record s pages done failed)) void)]))
;; Rally draws a page, and so has its picture made, when that page's turn comes: on macOS and Linux before the system's dialog, and on Windows after it. So this work goes on until all are drawn.
(define (print-pictures! record s pages done failed)
  (define going? #t)
  (define ((once proc) v) (when going? (set! going? #f) (proc v)))
  (define stop-pictures!
    (pdf-on-paper s pages
                  (lambda (made)
                    (define finish! (once done))
                    (unless (to-printer! record made "Open the file in another program, and print it there."
                                         #:on-progress (lambda (drawn) (when (= drawn 1) (finish! made)))
                                         #:then (lambda (_) (finish! #f)))
                      (finish! #f)))
                  (once failed)))
  (lambda () (set! going? #f) (stop-pictures!)))
(define-command (print-pdf-pages [pages string-type #:prompt "Which pages, such as 3, or 12-40"])
  #:title "Print Pa&ges\u2026" #:help "Prints some pages of a PDF file." #:repeatable? #f #:applies (lambda (ctx) (and (pdf-in ctx) #t))
  (print-pdf! ctx (pdf-in ctx) pages))
(void (register! 'menu-item 'print-pdf-pages (menu-item 'print-pdf-pages 'file 40 25) #:scope (in-kind 'pdf)))

(for ([command (in-list '(export-as-pdf print-document))] [order (in-list '(10 20))])
  (void (register! 'menu-item command (menu-item command 'file 40 order))))
(void (register! 'key-binding (key-chord "Mod+P") (invocation-template 'print-document '())))
