#lang racket/base
;; Formatting commands on a Word document (docs/RICH-DOCUMENTS-DESIGN.md §3.3 rule 6, rd-surface-edit, #449),
;; run as the person runs them: the command by name on a selection, in the real, hidden main window. Each
;; checks the document's element, the native view's storage (patched per paragraph, and equal to a full
;; fill), the file as saved and read again, and Undo. The core's rules are in rackmac-docx/tests/format-test.rkt.
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")
(require (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt"))   ; Markdown's Language, so a note opens in it
(require rackunit racket/class racket/list racket/string racket/file
         "../rackmac/editor.rkt" "../rackmac/mode.rkt" "../rackmac/document-view.rkt"
         "../rackmac/command.rkt" "../rackmac/keymap.rkt" "../rackmac/toolbar.rkt" "../rackmac/input.rkt"
         "../rackmac/ext/word/docx-document.rkt" "../rackmac/ext/word/docx-view.rkt" "../rackmac/ext/word/lang-docx.rkt" "../rackmac/ext/base/commands.rkt"
         "../rackmac/ext/markdown/md-format.rkt" "../rackmac/ext/word/docx-format.rkt"
         (only-in "../rackmac/ext/word/docx-lib.rkt" open-docx docx-formatting paragraph-format docx-body all-paragraphs para-id)
         (only-in "../rackmac-docx/xml.rkt" x->string) (only-in "../rackmac-docx/model.rkt" block->x)
         "../rackmac-docx/tests/build.rkt")

(define f (open-test-window!))
(define (pump [n 8]) (for ([i n]) (pump-for! 0.01)))
(define dir (make-temporary-file "rackmac-docxfmt~a" 'directory))

(define styles-xml
  (string-append
   "<w:styles xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\">"
   "<w:style w:type=\"paragraph\" w:default=\"1\" w:styleId=\"Normal\"><w:name w:val=\"Normal\"/></w:style>"
   "<w:style w:type=\"paragraph\" w:styleId=\"Heading1\"><w:name w:val=\"heading 1\"/><w:basedOn w:val=\"Normal\"/><w:rPr><w:b/><w:sz w:val=\"32\"/></w:rPr></w:style>"
   "</w:styles>"))
(define numbering-xml
  (string-append
   "<w:numbering xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\">"
   "<w:abstractNum w:abstractNumId=\"0\"><w:lvl w:ilvl=\"0\"><w:start w:val=\"1\"/><w:numFmt w:val=\"decimal\"/><w:lvlText w:val=\"%1.\"/></w:lvl></w:abstractNum>"
   "<w:num w:numId=\"1\"><w:abstractNumId w:val=\"0\"/></w:num></w:numbering>"))
(define (para id text [ppr ""])
  (format "<w:p w14:paraId=\"~a\">~a<w:r><w:t xml:space=\"preserve\">~a</w:t></w:r></w:p>" id
          (if (string=? ppr "") "" (format "<w:pPr>~a</w:pPr>" ppr)) text))
(define (open-sample)
  (define p (build-path dir (format "sample~a.docx" (current-milliseconds))))
  (call-with-output-file p #:exists 'truncate
    (lambda (o) (write-bytes (docx-bytes (string-append (para "00000001" "The Company shall pay the fee within thirty days.")
                                                        (para "00000002" "Notice must be given in writing.")
                                                        (para "00000003" "The end."))
                                         #:parts (list (cons "word/styles.xml" styles-xml) (cons "word/numbering.xml" numbering-xml))) o)))
  (define b (open-file! p))
  (set-current-buffer! b)
  (pump)
  b)

(define (view) (main-document-view))
(define (doc) (current-document))
(define (doc-text) (send (doc) document-text))
(define (stored) (storage-string (view)))
(define (select! a b) (send (doc) set-position a b) (pump 2))
(define (xml-of id) (x->string (block->x (for/first ([p (in-list (all-paragraphs (docx-body (send (doc) get-model))))] #:when (equal? (para-id p) id)) p))))
(define (contains? s sub) (and (regexp-match? (regexp-quote sub) s) #t))
(define (look)
  (for/list ([i (in-range (string-length (stored)))])
    (list (storage-attribute (view) 'bold i) (storage-attribute (view) 'italic i)
          (storage-attribute (view) 'underline i) (storage-attribute (view) 'strike i))))
(define (same-as-full-fill?)
  (define before (look))
  (send (view) refill!)
  (and (equal? before (look)) (equal? (stored) (doc-text))))
(define (reread) (open-docx (send (doc) file-bytes)))
(define (key-command b str) (let-values ([(kind name) (lookup-key (send b get-keymaps) (list (parse-key str)))]) name))
(define (run! name) (run-command name) (pump 3))

(test-case "Bold: the command, the key, the storage, the file, Undo"
  (define b (open-sample))
  (define original (send (doc) file-bytes))
  (select! 4 11)                                   ; "Company"
  (check-equal? (key-command b "Mod-b") 'toggle-bold)
  (run! 'toggle-bold)
  (check-true (contains? (xml-of "00000001") "<w:b/>"))
  (check-true (storage-attribute (view) 'bold 5))
  (check-false (storage-attribute (view) 'bold 0))
  (check-true (same-as-full-fill?) "the patched storage equals a full fill")
  (check-equal? (send (doc) get-start-position) 4 "the selection stays")
  (check-true (send b is-modified?))
  (define again (reread))
  (check-true (contains? (x->string (block->x (car (all-paragraphs (docx-body again))))) "<w:b/>") "saved and read again")
  (run! 'toggle-bold)                              ; off again
  (check-false (storage-attribute (view) 'bold 5))
  (check-false (contains? (xml-of "00000001") "<w:b"))
  (run! 'undo)                                     ; undoes the second toggle
  (check-true (storage-attribute (view) 'bold 5))
  (run! 'undo)
  (check-equal? (send (doc) file-bytes) original "undo gives the original file")
  (check-true (same-as-full-fill?)))

(test-case "Italic and Strikethrough ride the same commands; Underline is the .docx's own"
  (open-sample)
  (select! 4 11)
  (run! 'toggle-italic)
  (check-true (contains? (xml-of "00000001") "<w:i/>"))
  (run! 'toggle-strikethrough)
  (check-true (contains? (xml-of "00000001") "<w:strike/>"))
  (run! 'docx-underline)
  (check-true (contains? (xml-of "00000001") "<w:u w:val=\"single\"/>"))
  (check-true (> (storage-attribute (view) 'underline 5) 0))
  (check-true (same-as-full-fill?))
  (check-equal? (key-command (current-buffer) "Mod-u") 'docx-underline))

(test-case "no selection: the word at the caret"
  (open-sample)
  (select! 6 6)                                    ; inside "Company"
  (run! 'toggle-bold)
  (check-true (storage-attribute (view) 'bold 4))
  (check-true (storage-attribute (view) 'bold 10))
  (check-false (storage-attribute (view) 'bold 3))
  (check-false (storage-attribute (view) 'bold 11)))

(test-case "alignment, indent, spacing: paragraph properties, saved and re-read"
  (open-sample)
  (select! 2 40)                                   ; paragraph one only
  (run! 'docx-align-center)
  (check-true (contains? (xml-of "00000001") "<w:jc w:val=\"center\"/>"))
  (check-equal? (key-command (current-buffer) "Mod-e") 'docx-align-center)
  (check-equal? (key-command (current-buffer) "Mod-l") 'docx-align-left)
  (check-equal? (key-command (current-buffer) "Mod-]") 'docx-indent-more)
  (check-equal? (key-command (current-buffer) "Mod-[") 'docx-indent-less)
  (run! 'docx-indent-more)
  (check-true (contains? (xml-of "00000001") "w:left=\"720\""))
  (run! 'docx-line-double)
  (check-true (contains? (xml-of "00000001") "w:line=\"480\""))
  (check-true (contains? (xml-of "00000001") "w:left=\"720\"") "line spacing kept the indent")
  (define d (reread))
  (define h (paragraph-format (docx-formatting d) (car (all-paragraphs (docx-body d)))))
  (check-equal? (hash-ref h 'jc) "center")
  (check-equal? (hash-ref h 'ind-left) 720)
  (check-equal? (hash-ref h 'line) 480)
  (check-true (same-as-full-fill?)))

(test-case "numbered list: the label is drawn, later paragraphs follow, the patched view equals a full fill"
  (open-sample)
  (select! 2 2)
  (run! 'docx-numbered-list)
  (check-true (contains? (xml-of "00000001") "<w:numId w:val=\"1\"/>"))
  (check-equal? (length (send (view) get-labels)) 1)
  (check-true (same-as-full-fill?))
  (select! 60 60)                                   ; paragraph two
  (run! 'docx-numbered-list)
  (check-true (contains? (xml-of "00000002") "<w:numId w:val=\"1\"/>"))
  (check-equal? (length (send (view) get-labels)) 2 "both paragraphs are numbered")
  (check-true (same-as-full-fill?))
  (run! 'undo) (run! 'undo)
  (check-false (contains? (xml-of "00000001") "numPr")))

(test-case "Styles: Heading 1 applies the document's style; Title is not in this document, so it is dimmed"
  (open-sample)
  (select! 2 2)
  (check-true (command-enabled? (find-command 'docx-style-heading-1)))
  (check-false (command-enabled? (find-command 'docx-style-title)))
  (run! 'docx-style-heading-1)
  (check-true (contains? (xml-of "00000001") "<w:pStyle w:val=\"Heading1\"/>"))
  (check-true (storage-attribute (view) 'bold 3) "the heading's bold shows")
  (run! 'docx-style-normal)
  (check-false (contains? (xml-of "00000001") "pStyle")))

(test-case "Insert Link: the address is asked for; the text becomes a link; ⌘K reaches it"
  (open-sample)
  (select! 4 11)
  (parameterize ([docx-link-prompt (lambda (current) "https://example.com/x")])
    (run! 'insert-link))
  (check-true (contains? (xml-of "00000001") "<w:hyperlink"))
  (check-equal? (doc-text) "The Company shall pay the fee within thirty days.\nNotice must be given in writing.\nThe end.")
  (check-true (same-as-full-fill?))
  (define d (reread))
  (check-true (contains? (x->string (block->x (car (all-paragraphs (docx-body d))))) "w:hyperlink"))
  (parameterize ([docx-link-prompt (lambda (current) "")])
    (run! 'insert-link))
  (check-false (contains? (xml-of "00000001") "<w:hyperlink")))

(test-case "Track Changes on: formatting is recorded (rPrChange, pPrChange); accept and reject resolve it"
  (open-sample)
  (send (doc) set-track-changes! #t)
  (select! 4 11)
  (run! 'toggle-bold)
  (check-true (contains? (xml-of "00000001") "<w:rPrChange"))
  (select! 2 2)
  (run! 'docx-align-right)
  (check-true (contains? (xml-of "00000001") "<w:pPrChange"))
  (check-true (same-as-full-fill?))
  (run! 'docx-reject-all)
  (check-false (contains? (xml-of "00000001") "Change"))
  (check-false (contains? (xml-of "00000001") "<w:b/>"))
  (check-true (same-as-full-fill?)))

(test-case "a document that refuses typing refuses formatting too, and its commands are dimmed"
  (open-sample)
  (select! 4 11)
  (parameterize ([docx-editing-enabled #f])
    (send (doc) set-typing-refusal! "Typing is not available.")
    (check-false (command-enabled? (find-command 'docx-underline)))
    (check-false (command-enabled? (find-command 'docx-align-center))))
  (send (doc) set-typing-refusal! #f)
  (check-true (command-enabled? (find-command 'docx-underline))))

(test-case "the Format group is on the .docx toolbar only"
  (define in-docx (for/list ([g (in-list (toolbar-items-for 'docx-mode))] #:when #t [it (in-list g)]) (toolbar-item-command it)))
  (for ([c '(toggle-bold toggle-italic docx-underline insert-link docx-style-menu docx-align-menu docx-bulleted-list docx-numbered-list)])
    (check-not-false (memq c in-docx) (format "~a on a .docx" c)))
  (define in-text (for/list ([g (in-list (toolbar-items-for 'text-mode))] #:when #t [it (in-list g)]) (toolbar-item-command it)))
  (check-false (memq 'docx-underline in-text)))

(define (format-menu-labels)
  (define bar (send (main-frame) get-menu-bar))
  (define m (for/first ([m (in-list (send bar get-items))] #:when (equal? (send m get-label) "Format")) m))
  (and m (begin (send m on-demand)
                (for/list ([i (in-list (send m get-items))])
                  (if (is-a? i separator-menu-item%) "---"
                      (cons (regexp-replace #px"(\t.*|  .*)$" (send i get-label) "") (send i is-enabled?)))))))

(test-case "the Format menu of a .docx holds what applies to it, and a note's Format menu is as it was"
  (open-sample)
  (select! 4 11)
  (define labels (format-menu-labels))
  (define names (filter pair? labels))
  (define (item n) (assoc n names))
  (for ([n '("Bold" "Italic" "Strikethrough" "Underline" "Insert Link…" "Center" "Align Right" "Justify" "Increase Indent" "Decrease Indent"
             "Single Line Spacing" "1.5 Line Spacing" "Double Line Spacing" "Space Before Paragraph" "Space After Paragraph"
             "Bulleted List" "Numbered List" "Normal" "Heading 1")])
    (check-true (and (item n) (cdr (item n)) #t) (format "~a is lit in a .docx" n)))
  (check-false (cdr (item "Title")) "Title is in the menu but this document has no Title style")
  (for ([n '("Heading 2" "Heading 3")]) (check-false (cdr (item n)) (format "~a: the document has no such style" n)))
  (for ([n '("Checklist" "Quote" "Mark Done" "Insert Row Above" "Sort Table by Column" "Body Text")])
    (check-false (item n) (format "~a is Markdown's, not in a .docx's Format menu" n)))
  ;; Inline Code, Insert Horizontal Rule and Insert Table share a menu group with Bold and Insert Link
  ;; (md-format.rkt's orders 12, 21, 22 are in groups 1 and 2): they stay, dimmed, as on a Docling page.
  (for ([n '("Inline Code" "Insert Horizontal Rule" "Insert Table")])
    (check-false (cdr (item n)) (format "~a is dimmed in a .docx" n)))
  ;; a note keeps its own menu, with none of ours
  (define note (new-buffer! "n.md" #:mode 'markdown-mode))
  (set-current-buffer! note)
  (define note-names (map car (filter pair? (format-menu-labels))))
  (check-not-false (member "Heading 1" note-names))
  (for ([n '("Underline" "Center" "Increase Indent" "Normal")]) (check-false (member n note-names) (format "~a is not in a note's Format menu" n))))

(test-case "taking a paragraph out of a list renumbers the untouched paragraphs after it, in the patched view"
  (open-sample)
  (select! 2 2) (run! 'docx-numbered-list)
  (select! 60 60) (run! 'docx-numbered-list)        ; paragraph two, labelled 2.
  (define two (map (lambda (l) l) (send (view) get-labels)))
  (select! 2 2) (run! 'docx-numbered-list)           ; off for paragraph one: paragraph two becomes 1.
  (define after (send (view) get-labels))
  (check-equal? (length after) 1)
  (send (view) refill!)
  (check-equal? (send (view) get-labels) after "the patched labels are what a full fill draws")
  (check-not-equal? after two "the label of the paragraph nobody touched changed"))
