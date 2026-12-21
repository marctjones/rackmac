#lang racket/base
;; A Docling page in the Outline (headings.rkt's Language capability) and its JSON view (Show JSON,
;; ⌥⌘U): the title and section headers are the headings, at the levels the page draws them, and
;; Show JSON puts the document's JSON, with the edits, in the editor read-only and Show Page returns.
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit "docling-page-util.rkt" racket/file racket/class racket/list racket/string  racket/runtime-path
         "../rackmac/editor.rkt" "../rackmac/mode.rkt" "../rackmac/modes.rkt" "../rackmac/command.rkt"
         "../rackmac/headings.rkt" "../rackmac/hook.rkt" "../rackmac/annotations.rkt"
         "../rackmac/ext/docling/lang-docling.rkt" "../rackmac/ext/docling/docling-view.rkt" "../rackmac/ext/docling/model/json.rkt")

(define dir (make-temporary-file "rackmac-docling-outline~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string dir)))
(define-runtime-path fixtures "data/docling")
(define (open name)
  (define p (make-temporary-file (string-append "~a-" name) #f dir))
  (delete-file p)
  (copy-file (build-path fixtures name) p)
  (open-file! p))
(define (original name) (file->string (build-path fixtures name)))

(test-case "the Outline lists the title and the section headers, at the page's levels"
  (check-not-false (headings-provider-for 'docling-mode))
  (define b (open "text_document_01.odt.json"))
  (define hs (buffer-headings b))
  (check-true (pair? hs))
  (check-equal? (doc-heading-level (first hs)) 1)
  (check-equal? (doc-heading-text (first hs)) "Title")
  (check-equal? (doc-heading-level (second hs)) 2 "a level-1 section header is drawn as a level-2 heading")
  (for ([h hs])
    (check-equal? (page-string b (doc-heading-start h) (doc-heading-end h)) (doc-heading-text h)))
  (check-equal? (map doc-heading-text (buffer-headings (open "docx_comments.docx.json"))) '("Document with Comments")))

(test-case "the Outline follows edits, and is told when the page changes"
  (define b (open "docx_comments.docx.json"))
  (define told '())
  (define probe (lambda (doc) (set! told (cons doc told))))
  (add-hook! 'headings-changed probe)
  (send (pg b) insert "New " 1)
  (remove-hook! 'headings-changed probe)
  (check-not-false (memq b told) "'headings-changed ran")
  (check-equal? (map doc-heading-text (buffer-headings b)) '("New Document with Comments")))

(test-case "a document that is not a page has no headings"
  (define b (open "docx_comments.docx.json"))
  (docling-show-source! b)
  (check-equal? (buffer-headings b) '()))

(test-case "Show JSON puts the JSON in the editor read-only; Show Page returns, edits kept"
  (define b (open "docx_comments.docx.json"))
  (set-current-buffer! b)
  (check-true (command-enabled? (find-command 'toggle-docling-source)))
  (send (pg b) insert "Edited: " (add1 (string-length "")))
  (define json (send b file-bytes))
  (run-command 'toggle-docling-source)
  (check-true (docling-source-view? b))
  (check-equal? (page-string b) (bytes->string/utf-8 json) "the JSON, with the edit")
  (check-true (string-contains? (page-string b) "Edited: Document with Comments"))
  (check-regexp-match #rx"read-only" (send b read-only-reason))
  (send (pg b) insert "x" 0)
  (check-equal? (page-string b) (bytes->string/utf-8 json) "typing changes nothing")
  (check-equal? (send b file-bytes) json "Save writes the same file")
  (check-true (command-checked? (find-command 'toggle-docling-source)))
  (check-equal? (document-annotations b) '() "no comments on a JSON view")
  (run-command 'toggle-docling-source)
  (check-false (docling-source-view? b))
  (check-false (send b read-only-reason) "the page is editable again (the engine holds the page)")
  (check-true (string-prefix? (page-string b) "Edited: Document with Comments\n") "the page, with the edit")
  (check-equal? (send b file-bytes) json)
  (check-equal? (length (document-annotations b)) 3 "the comments are back"))
