#lang rackmac/part
;; .docx documents (docs/WORD-PROCESSOR.md), OpenDocument texts and .rtf files. A .docx opens as a formatted text and is edited as one. What is saved is the file it came from,
;; with the paragraphs that were changed. So is a Docling document (docling.rkt), with those of these commands that its file has a place for.
(require racket/list racket/string rackmac/docx rackmac/shell rackmac/text "change-commands.rkt" "comment-commands.rkt" "compare-commands.rkt" "docling.rkt" "everyday-commands.rkt" "file.rkt" "format.rkt" "heard.rkt" "language-commands.rkt" "limits.rkt" "list-typing.rkt" "layout-commands.rkt" "old-word.rkt" "link-commands.rkt" "look.rkt" "margins.rkt" "paragraphs.rkt" "paste.rkt" "prose.rkt" "reference-commands.rkt" "table-commands.rkt" "to-read.rkt" "typing.rkt")
(provide start)

(define (start _grants)
  (register! 'kind-words 'docx (kind-words ".docx" ".docx documents" "New .&docx Document" 20))
  (register! 'document-kind 'docx
             (make-text-kind 'docx #:files '("*.docx") #:empty (lambda () (decode (new-docx)))
                             #:doc "A .docx document: paragraphs, tables and what is in them, formatted."
                             #:decode decode #:encode (lambda (document _file) (encode document))))
  ;; An OpenDocument text is a .docx document in memory (rackmac-shell/docx.rkt), so its kind is a child of this one and has all that is registered below.
  (register! 'kind-words 'open-text (kind-words ".odt" #f #f 0))
  (register! 'document-kind 'open-text
             (make-text-kind 'open-text #:parent 'docx #:files '("*.odt" "*.ott") #:empty (lambda () ((decode-other 'odt) (new-in-format 'odt)))
                             #:doc "An OpenDocument text, as LibreOffice writes it: paragraphs, tables and what is in them, formatted."
                             #:decode (decode-other 'odt) #:encode (lambda (document _file) (encode-other document))))
  ;; And so is an .rtf file.
  (register! 'kind-words 'rtf (kind-words ".rtf" #f #f 0))
  (register! 'document-kind 'rtf
             (make-text-kind 'rtf #:parent 'docx #:files '("*.rtf") #:empty (lambda () ((decode-other 'rtf) (new-in-format 'rtf)))
                             #:doc "An .rtf file, as WordPad and TextEdit write it: paragraphs, tables and what is in them, formatted."
                             #:decode (decode-other 'rtf) #:encode (lambda (document _file) (encode-other document))))
  (for ([kind (in-list '(open-text rtf))])
    (register! 'command 'wordprocessor-copy-as-docx
               (make-command 'wordprocessor-copy-as-docx open-docx-copy! #:title "Open a Copy as .&docx" #:repeatable? #f
                             #:help "Opens a copy of this document as a .docx file. The document itself stays as it is.")
               #:scope (in-kind kind))
    (register! 'menu-item 'wordprocessor-copy-as-docx (menu-item 'wordprocessor-copy-as-docx 'file 20 20) #:scope (in-kind kind)))
  (define here (in-kind 'docx))
  (register! 'command 'wordprocessor-prepare-to-send
             (make-command 'wordprocessor-prepare-to-send prepare-to-send! #:title "Prepare to &Send\u2026" #:repeatable? #f
                           #:help "Opens a copy for somebody else, as a .docx file: without names, comments and what else is only for the people who wrote it. The document itself stays as it is."
                           #:arguments (list (make-argument 'keep (one-of-type "content" sending-choices) #:prompt "What the copy has")))
             #:scope here)
  (register! 'menu-item 'wordprocessor-prepare-to-send (menu-item 'wordprocessor-prepare-to-send 'file 20 30) #:scope here)
  (register! 'change-filter 'wordprocessor-typing typed-in-lists #:scope here
             #:doc "Gives new text the look of what is round it, and leaves what could not be saved as it is.")
  (for ([key (in-list item-keys)]) (register! 'typing-key (car key) (cdr key) #:scope here))
  (add-commands! here)
  (add-everyday-commands! here)
  (add-paragraph-commands! here)
  (add-paste! here)
  (add-link-commands! here)
  (add-table-commands! here)
  (add-comment-commands! here)
  (add-change-commands! here)
  (add-compare-commands! here)
  (add-layout-commands! here)
  (add-reference-commands! here)
  (add-language-commands! here)
  (add-limits!)
  (register! 'derived 'wordprocessor-look (derived wordprocessor-look 40) #:scope here #:doc "How a .docx document looks: fonts, sizes, colours, numbers.")
  (register! 'derived 'wordprocessor-breaks (derived break-marks 40) #:scope here #:doc "The page breaks and section breaks of a .docx document, in words.")
  (register! 'derived 'wordprocessor-breaks-on-pages (derived break-marks-on-pages 40) #:scope here #:doc "The same where the document is on pages, which show most of them.")
  (register! 'derived 'wordprocessor-numbers (derived wordprocessor-numbers 40) #:scope here #:doc "The numbers and bullets of a .docx document.")
  (register! 'derived 'wordprocessor-pictures (derived wordprocessor-pictures 40) #:scope here #:doc "The pictures of a .docx document.")
  ;; the notes later than the marks, which have found the same by then
  (register! 'derived 'wordprocessor-old-references (derived old-reference-marks 500 #:paper? #f) #:scope here #:doc "Marks the cross-references of a .docx document that are out of date.")
  (register! 'derived 'wordprocessor-old-reference-notes (derived old-reference-notes 1000 #:paper? #f) #:scope here #:doc "Says of each of them what it would say now.")
  (register! 'text-decorations 'wordprocessor
             (lambda (record) (filter values (for/list ([name (in-list '(wordprocessor-look wordprocessor-numbers wordprocessor-pictures))]) (its name record)))) #:scope here)
  (register! 'derived 'wordprocessor-comment-marks (derived comment-marks 40 #:paper? #f) #:scope here #:doc "Marks the words that have a comment.")
  (register! 'selection-decorations 'wordprocessor
             (lambda (record _selection) (filter values (list (its 'wordprocessor-comment-marks record) (its 'wordprocessor-old-references record)))) #:scope here)
  (register! 'page-decorations 'wordprocessor
             (lambda (record pages?) (filter values (list (its (if pages? 'wordprocessor-breaks-on-pages 'wordprocessor-breaks) record)))) #:scope here)
  (register! 'text-pages 'wordprocessor (lambda (record) (pages-in (document-record-value record))) #:scope here)
  (register! 'edge-decorations 'wordprocessor (lambda (document) (list (wordprocessor-look document #:close? #t) (wordprocessor-numbers document) (edge-pictures document))) #:scope here)
  (register! 'paper-sections 'wordprocessor (lambda (record) (paper-sections-in (document-record-value record))) #:scope here)
  (register! 'derived 'wordprocessor-feet (derived feet 40) #:scope here #:doc "The footnotes of a .docx document, for the foot of its pages.")
  (register! 'page-feet 'wordprocessor (lambda (record) (feet-now (document-record-value record) (or (its 'wordprocessor-feet record) (hash)))) #:scope here)
  (register! 'margin-typing 'wordprocessor margin-typing #:scope here)
  (register! 'paper-notes 'wordprocessor (lambda (record) (notes-for-paper (document-record-value record))) #:scope here)
  (register! 'derived 'wordprocessor-headings (derived headings 40) #:scope here #:doc "The headings of a .docx document.")
  (register! 'text-outline 'wordprocessor (lambda (record) (map (lambda (h) (apply outline-entry h)) (or (its 'wordprocessor-headings record) '()))) #:scope here)
  (register! 'derived 'wordprocessor-notes (derived notes 40) #:scope here #:doc "The comments, notes and tracked changes of a .docx document.")
  (register! 'text-notes 'wordprocessor
             (lambda (record)
               (define all (append (or (its 'wordprocessor-notes record) '()) (or (its 'wordprocessor-old-reference-notes record) '())))
               (map (lambda (n) (apply margin-note n)) (sort all < #:key third)))
             #:scope here)
  (register! 'derived 'wordprocessor-heard (derived what-is-heard 300 #:paper? #f) #:scope here #:doc "What a screen reader says of the places of a .docx document.")
  (register! 'heard-at-caret 'wordprocessor (lambda (record place before) (heard-at (its 'wordprocessor-heard record) (document-record-value record) place before)) #:scope here)
  (register! 'text-links 'wordprocessor link-in #:scope here)
  (for ([kind (in-list '(docx open-text rtf doc))]) (register! 'prose kind (lambda (record from to) (prose (document-record-value record) from to))))
  (add-old-word!)
  (add-docling!)
  (add-texts-to-read!))

(define (its name record) (hash-ref (document-record-derived record) name #f))

(define (link-in record place)
  (define document (document-record-value record))
  (define p (link-of document place))
  (define heading (and p (heading-of-entry document place)))
  (define words (and p (rope-ref-string (document-text document) (first p) (second p))))
  (cond [heading (command-link (first p) (second p) words (second heading) 'wordprocessor-go-to-entry (list place))]
        [else (and p (document-link (first p) (second p) (fourth p) words))]))
