#lang rackmac/part
;; What a note does with what is pasted or dropped into it (rackmac #963):
;;
;; - A picture shows where it was put. Any other file becomes a link to it, and a note in the same folder one by its name, [[Other]]. The window keeps the files (brought-in.rkt).
;; - A web address that is pasted over chosen words makes them a link.
;; - Paste with Formatting puts what another program copied there as Markdown, with its headings, lists, tables and links (#613). Paste puts its words alone, as the owner
;;   decided (docs/DECISIONS.md, 2026-12-18).
;;
;; Copy and Cut give other programs the place as HTML too, so that Word and Outlook show it with its headings, lists and tables. Where the note shows its marks, and in the words
;; that go with it always, it is Markdown.
(require racket/string rackmac/markdown rackmac/shell "editing.rkt" "marks.rkt")
(provide add-arrivals!)

(define (what-stands-for form came chosen)
  (case form
    [(text) (link-over (string-trim came) chosen)]
    [(files) (string-join (map file-in-words came) "\n")]
    [else #f]))

;; An address over another takes its place.
(define (link-over address words)
  (and (web-address? address)
       (not (regexp-match? #px"^\\s*$|[][\r\n`]" words))
       (not (web-address? (string-trim words)))
       (format "[~a](~a)" words (in-parentheses address))))

(define (file-in-words f)
  (define name (arrived-file-name f))
  (define stem (regexp-replace #px"(?<=.)[.][^.]*$" name ""))
  (cond
    [(arrived-file-picture? f) (format "![~a](~a)" (escaped stem) (arrived-file-target f))]
    [(and (arrived-file-beside? f) (regexp-match? #rx"(?i:[.]md)$" name) (nameable? stem)) (format "[[~a]]" stem)]
    [else (format "[~a](~a)" (escaped name) (arrived-file-target f))]))

(define (add-arrivals!)
  (register! 'text-arrivals 'markdown what-stands-for #:scope here)
  (register! 'text-copies 'markdown (lambda (record from to) (list (copied-as-html (parsed (document-record-value record)) from to))) #:scope here)
  (register! 'text-copies 'markdown (lambda (_record _from _to) '()) #:scope (in-mode 'markdown-source #:kind 'markdown))
  (register! 'command 'paste-formatted
             (make-command 'paste-formatted (lambda (ctx) (void (run-named-command 'paste-as-markdown ctx '(html rtf text))))
                           #:title "Paste with &Formatting" #:repeatable? #f #:applies in-writable-note?
                           #:help "Pastes what was copied in another program with its headings, lists, tables, links, bold and italic. Paste puts only the words there.")
             #:scope here)
  (register! 'menu-item 'paste-formatted (menu-item 'paste-formatted 'edit 20 15) #:scope here)
  (register! 'command 'insert-file
             (make-command 'insert-file (lambda (ctx) (void (run-named-command 'bring-files ctx "Insert Pictures or Files")))
                           #:title "Insert Pictures or &Files\u2026" #:help "Shows pictures in the note, which are kept beside it, and links to other files." #:repeatable? #f
                           #:applies in-writable-note?)
             #:scope here)
  (register! 'menu-item 'insert-file (menu-item 'insert-file 'format 50 20) #:scope here))
