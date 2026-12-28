#lang racket/base
;; Export as Web Page: a note as one .html file with its pictures in it (rackmac #902). rackmac-notes/web.rkt writes it; the answers of the views, the pictures and the drawn charts and
;; diagrams come as for Word (markdown-word.rkt).
(require racket/match
         (only-in "../rally/rally/main.rkt" call-soon) (only-in "../rally/rally/editor.rkt" rope->string)
         (except-in "../rackmac-kernel/main.rkt" register! define-command) "markdown-as-shell.rkt" (only-in "../rackmac-kernel/window.rkt" kernels-own) (only-in "../rackmac-kernel/part/text.rkt" document-text)
         "../rackmac-notes/web.rkt" "elsewhere.rkt" "entries.rkt" "exporting.rkt" "markdown-results.rkt" (only-in "markdown-word.rkt" call-with-drawings is-note? without) "menus.rkt" "workspace.rkt")
(provide add-markdown-web!)

(define export!
  (kernels-own
   (lambda (text source title path)
     (text-with-results text title
       (lambda (text)
         (void (thread (lambda ()
                         (define made
                           (call-with-drawings text source
                             (lambda (doc picture drawn) (let-values ([(page missing) (note->web-page doc #:title title #:picture picture #:drawn drawn)]) (cons (string->bytes/utf-8 page) missing)))))
                         (call-soon (lambda ()
                                      (match made
                                        [(cons bytes missing) (write-export! path "web page" bytes (without missing))]
                                        [why (tell-export! (string-append "The web page was not made. " why))])))))))))))

(define (add-markdown-web!)
(define-command (export-as-web-page)
  #:title "Export as Web Pa&ge\u2026" #:help "Saves the note as one web page with its pictures in it, which any browser opens. The note stays as it is." #:repeatable? #f #:applies is-note? #:scope (in-kind 'markdown)
  (let* ([record (context-record ctx)] [source (document-record-source record)] [path (and (path? source) source)] [text (rope->string (document-text (context-value ctx)))])
    (call-soon (lambda () (choose-export! record "Web Page" ".html" (lambda (to) (export! text path (title-of record) to)))))))
(void (register! 'menu-item 'export-as-web-page (menu-item 'export-as-web-page 'file 40 6) #:scope (in-kind 'markdown))))
