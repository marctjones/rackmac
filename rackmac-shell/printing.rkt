#lang racket/base
;; Print, and Export as PDF (rackmac #777, #902): the pages of a text, which are the same for both. They are Rally's own pages, laid out anew for paper: in the light look, in letters
;; for paper, and without what is only for the screen, such as the numbers of the lines and the mark of the caret's line. The person's text size is for the screen too.
;;
;; There are two sorts of text here. The sizes of a note are multiples of the letters', so it is laid out in points. A word processor's document says its own sizes, which are shown
;; at 96 pixels to the inch: it is laid out in those pixels, as in the window, and drawn at the paper's true size, so that lines and pages end where the window has them. Its
;; paper, margins, headers and footers are its own (paper.rkt).
(require racket/contract/base racket/list racket/string
         (only-in "../rally/rally/main.rkt" call-soon make-system-look pages->pdf print-page-height print-page-width print-page? print-pages! system-theme theme-font)
         (only-in "../rally/rally/draw.rkt" font-size font-with rgba)
         (only-in "../rally/rally/element.rkt" style-rule theme-refine)
         (only-in "../rally/rally/editor.rkt" changes changes-apply decoration-set decoration-set-map decoration-set? make-editor-state page-setup paginate-text style-range text-style)
         (only-in "../rally/rally/text.rkt" property-set-map)
         "../rackmac-kernel/main.rkt"
         (only-in "../rackmac-kernel/part/text.rkt" document-properties document-text rope-length [document? text?])
         "decorations.rkt" "derived.rkt" "entries.rkt" "exporting.rkt" "look.rkt" "menus.rkt" "on-paper.rkt" "paper.rkt" "settings.rkt" (only-in "to-read.rkt" format-to-read-name texts-to-read) (only-in "window.rkt" open-shell!) "workspace.rkt")
(provide print-document export-as-pdf
         (contract-out
          [prints? (-> context? boolean?)]
          [pages-of (-> document-record? workspace? view-id? (-> (listof print-page?) any) (-> exn:fail? any) void?)]))      ; for the window's thread

(define (prints? ctx)
  (define record (context-record ctx))
  (and (context-view ctx) record (or (memq (document-record-kind record) '(text code markdown)) (own-sizes? record (context-workspace ctx) (context-view ctx))) (text? (document-record-value record)) #t))

(define-values (letters-size code-size) (values 11 9))      ; in points
(define usual-size (font-size (theme-font (system-theme (make-system-look)))))
;; Everything in a page follows the size of the theme's letters. Its scroll bar has no colour, since Rally draws one on every page but the last (rally #610).
(define (light text-scale)
  (theme-refine (system-theme (make-system-look #:scheme 'light #:text-scale text-scale))
                'text-view (list (style-rule #:part 'scroll-bar 'background (rgba 0 0 0 0)))))
(define paper-theme (light (/ letters-size usual-size)))
(define margin 64)

;; Of the word processor's sort: one that has paper of its own, or that only shows as such a document does.
(define shown-as-word (cons 'docling (map format-to-read-name texts-to-read)))
(define (own-sizes? record w view) (and (or (memq (document-record-kind record) shown-as-word) (paper-of record w view)) #t))
(define word-theme (light 1))
(define word-font (theme-font word-theme))
(define usual-margin 72)        ; for one that does not say

;; done: is given the pages, or failed what went wrong. It ends before that: how the text looks is worked out first, and what is in it, such as a picture, is read.
(define (pages-of record w view done failed)
  (with-all-derived! record w
    (lambda (record)
      (lay-out record (struct-copy workspace w [documents (hash-set (workspace-documents w) (document-record-ref record) record)]) view done failed))))
(define (lay-out record w view done failed)
  (define value (document-record-value record))
  (define word? (own-sizes? record w view))
  (define fixed? (and (not word?) (setting-in-view 'editor.fixed-width w view)))
  (define spacing (if word? 1 (setting-in-view 'editor.line-spacing w view)))
  (define letters (if word? (text-style #:size (paper-text-size 1 word-font)) (text-style #:family (and fixed? 'code))))
  (define paper (make-paper view w (text-look 1 letters #t spacing #f)))
  (define looks (decorations-for record w view #:pages? word?))
  (define (made)
    (parameterize ([current-paper paper])
      (if word?
          (word-pages value looks (paper-of record w view) (sections-for record w view) (notes-for record w view))
          (paginate-text (make-editor-state (document-text value) #:properties (document-properties value))
                         (page-setup #:margins margin #:footer numbered)
                         #:font (and fixed? (font-with (theme-font paper-theme) #:size code-size #:family 'monospace))
                         #:line-spacing spacing #:decorations looks #:theme paper-theme))))
  (let again ()
    (with-handlers ([exn:fail? failed])
      (define pages (made))
      (unless (find-answers! paper again) (done pages))))
  (void))

(define (numbered n count) (and (> count 1) (number->string n)))

;; ---- a word processor's document ------------------------------------------------------------------------

(define-registry-kind paper-sections
  #:key symbol? #:value (-> document-record? (listof paper-section?)) #:combine 'all #:access '(documents read)
  #:doc "The parts of a document that are printed on paper of their own, in order.")
(define-registry-kind paper-notes
  #:key symbol? #:value (-> document-record? (listof (cons/c string? string?))) #:combine 'all #:access '(documents read)
  #:doc "The footnotes and endnotes of a document, which are printed after its text: the mark and the words of each.")
(define ((asked kind) record w view)
  (define e (let ([all (resolve-every kind (scope-chain w (current-registry) view))]) (and (pair? all) (first all))))
  (if e (with-handlers ([exn:fail? (lambda (_e) '())]) ((entry-value e) record)) '()))
(define sections-for (asked 'paper-sections))
(define notes-for (asked 'paper-notes))

;; Rally lays out a text on one kind of paper (rally #621), so each section is a text by itself here. A note cannot be at the foot of its page yet (rally #520): all are after the text.
(define (word-pages value looks look sections notes)
  (define end (rope-length (document-text value)))
  (define all (if (pair? sections) sections (list (paper-section 0 end 'next #f look))))
  (define texts
    (for/list ([s (in-list all)] [last? (in-list (append (map (lambda (_) #f) (rest all)) '(#t)))])
      (text-part value looks (paper-section-from s) (paper-section-to s) (if last? notes '()))))
  (define (laid-out s t number count)
    (define look (paper-section-look s))
    (define-values (state its-looks) (apply values t))
    (paginate-text state
                   (if look (setup-of (struct-copy paper-look look [first-number number]) 1 word-font #:print? #t #:count count) (page-setup #:scale 4/3 #:margins usual-margin #:footer numbered))
                   #:font (font-with word-font #:size (* (font-size word-font) (paper-text-size 1 word-font)))
                   #:line-spacing (if look (paper-look-line-spacing look) 1) #:decorations its-looks #:theme word-theme))
  ;; -> the pages. count: how many they are, once that is known
  (define (lay-out count)
    (for/fold ([pages '()] [number 1] #:result pages) ([s (in-list all)] [t (in-list texts)])
      (define from (or (paper-section-number s) number))
      ;; an empty page, where the number asks for one
      (define skip (if (and (not (paper-section-number s)) (or (and (eq? (paper-section-start s) 'even) (odd? from)) (and (eq? (paper-section-start s) 'odd) (even? from)))) 1 0))
      (define its (laid-out s t (+ from skip) count))
      (values (append pages (if (= skip 1) (list (empty-like (first its))) '()) its) (+ from skip (length its)))))
  (define pages (lay-out #f))
  (if (and (pair? (rest all)) (ormap (lambda (s) (let ([l (paper-section-look s)]) (and l (pair? (paper-look-edges l))))) all)) (lay-out (length pages)) pages))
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

;; What a person asked for with ctx is made of the text as it was then. making: pages -> any, on the window's thread.
(define (with-pages ctx making)
  (define-values (record w view) (values (context-record ctx) (context-workspace ctx) (context-view ctx)))
  (call-soon
   (lambda ()
     (pages-of record w view (lambda (pages) (making record pages))
               (lambda (e) (tell-export! (format "The pages of \u201C~a\u201D could not be made. ~a" (title-of record) (exn-message e))))))))

(define (notes-after? record ctx)
  (define-values (w view) (values (context-workspace ctx) (context-view ctx)))
  (and (own-sizes? record w view) (pair? (notes-for record w view))))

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
                                             (if (notes-after? record ctx) ". Its footnotes are after the text" "")))))))))))

(define-command (print-document)
  #:title "&Print\u2026" #:help "Prints the document. The system's own dialog has the printers, the copies and the pages." #:repeatable? #f #:applies prints?
  (with-pages ctx
    (lambda (record pages)
      (cond
        [(not (print-pages! (open-shell!) pages #:title (title-of record)))
         (tell-export! "This system has no print dialog for Rackmac. Choose Export as PDF, and print that file.")]
        [(notes-after? record ctx) (tell-export! "On paper the footnotes are after the text." #:level 'info)]))))

(for ([command (in-list '(export-as-pdf print-document))] [order (in-list '(10 20))])
  (void (register! 'menu-item command (menu-item command 'file 40 order))))
(void (register! 'key-binding (key-chord "Mod+P") (invocation-template 'print-document '())))
