#lang racket/base
;; Print, and Export as PDF (rackmac #777, #902): the pages of a text, which are the same for both. They are Rally's own pages, laid out anew for paper: in the light look, in letters
;; for paper, and without what is only for the screen, such as the numbers of the lines and the mark of the caret's line. The person's text size is for the screen too.
;;
;; These are for the kinds whose sizes are all multiples of the letters' own. A document whose sizes are in pixels, such as Word's, has to be drawn smaller on paper than in
;; the window: `page-setup` has #:scale for that, which nothing here uses yet (rackmac #777).
(require racket/contract/base
         (only-in "../rally/rally/main.rkt" call-soon make-system-look pages->pdf print-page? print-pages! system-theme theme-font)
         (only-in "../rally/rally/draw.rkt" font-size font-with rgba)
         (only-in "../rally/rally/element.rkt" style-rule theme-refine)
         (only-in "../rally/rally/editor.rkt" make-editor-state page-setup paginate-text text-style)
         "../rackmac-kernel/main.rkt"
         (only-in "../rackmac-kernel/part/text.rkt" document-properties document-text [document? text?])
         "decorations.rkt" "derived.rkt" "exporting.rkt" "look.rkt" "menus.rkt" "on-paper.rkt" "settings.rkt" (only-in "window.rkt" open-shell!) "workspace.rkt")
(provide print-document export-as-pdf
         (contract-out
          [prints? (-> context? boolean?)]
          [pages-of (-> document-record? workspace? view-id? (-> (listof print-page?) any) (-> exn:fail? any) void?)]))      ; for the window's thread

(define (prints? ctx)
  (define record (context-record ctx))
  (and (context-view ctx) record (memq (document-record-kind record) '(text code markdown)) (text? (document-record-value record)) #t))

(define-values (letters-size code-size) (values 11 9))      ; in points
(define usual-size (font-size (theme-font (system-theme (make-system-look)))))
;; Everything in a page follows the size of the theme's letters. Its scroll bar has no colour, since Rally draws one on every page but the last (rally #610).
(define paper-theme
  (theme-refine (system-theme (make-system-look #:scheme 'light #:text-scale (/ letters-size usual-size)))
                'text-view (list (style-rule #:part 'scroll-bar 'background (rgba 0 0 0 0)))))
(define margin 64)

;; done: is given the pages, or failed what went wrong. It ends before that: how the text looks is worked out first, and what is in it, such as a picture, is read.
(define (pages-of record w view done failed)
  (with-all-derived! record w
    (lambda (record)
      (lay-out record (struct-copy workspace w [documents (hash-set (workspace-documents w) (document-record-ref record) record)]) view done failed))))
(define (lay-out record w view done failed)
  (define value (document-record-value record))
  (define fixed? (setting-in-view 'editor.fixed-width w view))
  (define spacing (setting-in-view 'editor.line-spacing w view))
  (define paper (make-paper view w (text-look 1 (text-style #:family (and fixed? 'code)) #t spacing #f)))
  (define (made)
    (parameterize ([current-paper paper])
      (paginate-text (make-editor-state (document-text value) #:properties (document-properties value))
                     (page-setup #:margins margin #:footer (lambda (n count) (and (> count 1) (number->string n))))
                     #:font (and fixed? (font-with (theme-font paper-theme) #:size code-size #:family 'monospace))
                     #:line-spacing spacing #:decorations (decorations-for record w view) #:theme paper-theme)))
  (let again ()
    (with-handlers ([exn:fail? failed])
      (define pages (made))
      (unless (find-answers! paper again) (done pages))))
  (void))

;; What a person asked for with ctx is made of the text as it was then. making: pages -> any, on the window's thread.
(define (with-pages ctx making)
  (define-values (record w view) (values (context-record ctx) (context-workspace ctx) (context-view ctx)))
  (call-soon
   (lambda ()
     (pages-of record w view (lambda (pages) (making record pages))
               (lambda (e) (tell-export! (format "The pages of \u201C~a\u201D could not be made. ~a" (title-of record) (exn-message e))))))))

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
                              (if (null? (cdr pages)) ", with one page" (format ", with ~a pages" (length pages))))))))))))

(define-command (print-document)
  #:title "&Print\u2026" #:help "Prints the document. The system's own dialog has the printers, the copies and the pages." #:repeatable? #f #:applies prints?
  (with-pages ctx
    (lambda (record pages)
      (unless (print-pages! (open-shell!) pages #:title (title-of record))
        (tell-export! "This system has no print dialog for Rackmac. Choose Export as PDF, and print that file.")))))

(for ([command (in-list '(export-as-pdf print-document))] [order (in-list '(10 20))])
  (void (register! 'menu-item command (menu-item command 'file 40 order))))
(void (register! 'key-binding (key-chord "Mod+P") (invocation-template 'print-document '())))
