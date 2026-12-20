#lang racket/base
;; What a Docling page adds to the menu bar and the toolbar (rackmac/lang-docling.rkt): a Paragraph menu
;; that frame.rkt shows only while one of its commands applies, and a toolbar group scoped to
;; 'docling-mode. Other documents see neither (tests/menu-snapshot-test.rkt pins their menus).
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit "docling-page-util.rkt" racket/file racket/class racket/list racket/string racket/gui/base racket/runtime-path
         "../rackmac/ext/base/commands.rkt" "../rackmac/ext/base/toolbar-defaults.rkt" "../rackmac/editor.rkt" "../rackmac/frame.rkt" "../rackmac/command.rkt"
         "../rackmac/toolbar.rkt" "../rackmac/ext/docling/lang-docling.rkt"
         "../rackmac/mode.rkt"
         (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt") (only-in "../rackmac/ext/code-languages/lang-code-engine.rkt")
         "../rackmac/app.rkt")   ; the core's startup; Base's commands and toolbar defaults (save, undo) are required above, not by app.rkt

(define dir (make-temporary-file "rackmac-docling-menu~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string dir)))
(define-runtime-path fixtures "data/docling")
(define f (make-main-frame))

(define (open name)
  (define p (make-temporary-file (string-append "~a-" name) #f dir))
  (delete-file p)
  (copy-file (build-path fixtures name) p)
  (define b (open-file! p))
  (set-current-buffer! b)
  b)

(define (menu-labels title)
  (define m (menu-for-title title))
  (and m (begin (send m on-demand)
                (for/list ([i (in-list (send m get-items))])
                  (if (is-a? i separator-menu-item%) "---" (send i get-label))))))
(define (top-menu-titles) (for/list ([m (in-list (send (send (main-frame) get-menu-bar) get-items))]) (send m get-label)))

(define paragraph-menu
  '("Title" "Heading 1" "Heading 2" "Heading 3" "Heading 4" "Heading 5" "Heading 6" "Text" "List Item" "---"
    "Code" "Formula" "Caption" "Footnote" "Checkbox" "---"
    "Move Paragraph Up" "Move Paragraph Down" "Move to Furniture" "Move to Body" "---"
    "Renumber List" "Make List Item Numbered" "Make List Item Bulleted" "---"
    "Show Source Page" "---"
    "Insert Line Break" "---"
    "Check Conversion" "Next Mark" "Previous Mark" "Fix This"))

(test-case "a Docling page has a Paragraph menu, after Format, with the paragraph commands"
  (open "docx_comments.docx.json")
  (check-equal? (menu-labels "Paragraph") paragraph-menu)
  (define titles (top-menu-titles))
  (check-equal? (take (drop titles (index-of titles "Format")) 2) '("Format" "Paragraph") "right after Format"))

(test-case "the items light up for what the caret is in: Paragraph Type needs a paragraph, the list items a list item"
  (define b (open "text_document_01.odt.json"))
  (define (enabled? name) (send (menu-for-title "Paragraph") on-demand) (send (menu-item-for name) is-enabled?))
  (define (at str) (send (pg b) set-position (+ 3 (caar (regexp-match-positions (regexp-quote str) (page-chars b))))))
  (at "Subtitle")
  (check-true (enabled? 'docling-type-heading-3))
  (check-false (enabled? 'docling-renumber-list) "a heading is not in a list")
  (at "numbered list 2")
  (check-true (enabled? 'docling-renumber-list))
  (check-true (enabled? 'docling-list-numbered)))

(test-case "the current type is checked in the menu"
  (define b (open "text_document_01.odt.json"))
  (send (pg b) set-position (+ 3 (caar (regexp-match-positions #rx"Heading level 2: A" (page-chars b)))))
  (send (menu-for-title "Paragraph") on-demand)
  (check-true (send (menu-item-for 'docling-type-heading-2) is-checked?))
  (check-false (send (menu-item-for 'docling-type-heading-1) is-checked?)))

(test-case "other documents have no Paragraph menu"
  ;; the two Languages are required above (app.rkt loads no feature now), so these are real Markdown and code tabs
  (check-not-false (find-mode 'markdown-mode))
  (check-not-false (find-mode 'racket-mode))
  (set-current-buffer! (new-buffer! "note.md" #:mode 'markdown-mode))
  (check-false (member "Paragraph" (top-menu-titles)))
  (set-current-buffer! (new-buffer! "code.rkt" #:mode 'racket-mode))
  (check-false (member "Paragraph" (top-menu-titles))))

(define (toolbar-commands mode) (map toolbar-item-command (append* (toolbar-items-for mode))))

(test-case "the toolbar has a Docling group for Docling pages only"
  (define docling (toolbar-commands 'docling-mode))
  (for ([c '(toggle-bold toggle-italic docling-underline insert-link docling-type-menu docling-list-bulleted docling-list-numbered
             toggle-docling-source save undo)])
    (check-not-false (memq c docling) (format "~a" c)))
  ;; not formatting: in the Paragraph menu and the palette, not the Format group (toolbar audit)
  (for ([c '(docling-move-up docling-move-down docling-show-source-page)])
    (check-false (memq c docling) (format "~a is not on the toolbar" c))
    (check-not-false (find-command c) (format "~a is still a command" c)))
  (for ([mode '(markdown-mode racket-mode text-mode)])
    (define other (toolbar-commands mode))
    (for ([c '(docling-underline docling-type-menu docling-list-numbered docling-move-up docling-show-source-page)])
      (check-false (memq c other) (format "~a is not in the ~a toolbar" c mode)))))

(test-case "the Paragraph Type button's popup lists every type"
  (define it (for/first ([i (in-list (append* (toolbar-items-for 'docling-mode)))] #:when (eq? (toolbar-item-command i) 'docling-type-menu)) i))
  (check-equal? (length (toolbar-item-items it)) 14)
  (for ([n (toolbar-item-items it)]) (check-not-false (find-command n) (format "~a" n))))
