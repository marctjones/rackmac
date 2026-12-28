#lang racket/base
;; Export as Word (rackmac #613, #902), as a person does it.
(require "isolated.rkt" "support.rkt" rackunit racket/file racket/path racket/string
         (only-in "../../rally/rally/draw.rkt" fill-rect! render-picture write-picture)
         (only-in "../../rackmac-docx/main.rkt" docx-pkg document-text open-docx) (only-in "../../rackmac-docx/package.rkt" package->bytes package-names package-ref)
         (only-in "../../rally/rally/test.rkt" click! find) "../settings.rkt" (only-in "../settings-window.rkt" open-settings!)
         "../../rackmac-kernel/main.rkt" "../files.rkt" "../folders.rkt" "../window.rkt" "../workspace.rkt")
(start-shell!)
(define shell (open-shell!))
(define (opened name text) (open-file! (put! name text)))
(define (exported view name)
  (choosing (file name)
    (run! view 'export-as-word)
    (until "the file" (lambda () (file-exists? (file name)))))
  (open-docx (file->bytes (file name))))
(define (media d) (length (filter (lambda (n) (regexp-match? #rx"^word/media/" n)) (package-names (docx-pkg d)))))

(test-case "Export as Word writes the note, and leaves it as it is"
  (define view (opened "Letter.md" "# Dear Ann\n\nThank **you**.\n"))
  (define d (exported view "Letter.docx"))
  (check-equal? (document-text d) "Dear Ann\nThank you.\n")
  (check-true (regexp-match? #rx"Letter" (package-ref (docx-pkg d) "docProps/core.xml")))
  (check-equal? (document-record-source (view-record (current-workspace) view)) (file "Letter.md"))
  (check-equal? (file->string (file "Letter.md")) "# Dear Ann\n\nThank **you**.\n")
  (until "the message" (lambda () (ormap (lambda (m) (regexp-match? #rx"Letter.docx.* is written" m)) (messages)))))

(test-case "pictures, drawings, charts and diagrams are in it, and a picture that is not there is named"
  (put! "red.png" (write-picture (render-picture 20 10 (lambda (g) (fill-rect! g "#cc0000" 0 0 20 10)))))
  (put! "line.svg" "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"40\" height=\"20\"><rect width=\"40\" height=\"20\" fill=\"blue\"/></svg>")
  (define view
    (opened "Pictures.md" (string-append "![red](red.png) ![line](line.svg) ![gone](gone.png)\n\n| m | n |\n|---|---|\n| a | 1 |\n| b | 2 |\n\n```chart\nkind: column\n```\n\n```mermaid\nflowchart TD\n  A[Ask] --> B[Answer]\n```\n")))
  (define d (exported view "Pictures.docx"))
  (check-equal? (media d) 4)
  (until "the message" (lambda () (ormap (lambda (m) (regexp-match? #rx"without the picture .gone.png." m)) (messages)))))

(test-case "a list of other notes is a table with its answer"
  (define notes (build-path (path-only (put! "beside.txt" "")) "Word notes"))
  (make-directory* notes)
  (display-to-file "- [ ] Call the printer about the paper\n" (build-path notes "Tasks.md"))
  (void (choosing notes (run! #f 'add-notes-folder)))
  (define d (exported (opened "list.md" "```view\ntasks\n```\n") "list.docx"))
  (check-true (string-contains? (document-text d) "Call the printer")))

(test-case "it is for notes, and never takes the place of a document that is open"
  (define plain (opened "plain.txt" "words"))
  (define ctx (make-context (current-workspace) #:view plain))
  (check-false (resolve 'command 'export-as-word (context-scope ctx)))
  (define view (opened "kept.txt" "mine"))
  (define note (opened "note.md" "words\n"))
  (choosing (file "kept.txt")
    (run! note 'export-as-word)
    (until "the message" (lambda () (ormap (lambda (m) (regexp-match? #rx"is open in Rackmac" m)) (messages)))))
  (check-equal? (file->string (file "kept.txt")) "mine"))
(close-all!)

(test-case "with a template that is chosen in Settings, the file has its styles; one that is gone is told, and no file is made"
  (define template (file "Office.dotx"))
  (call-with-output-file template (lambda (out) (write-bytes (package->bytes (docx-pkg (exported (opened "Base.md" "# T\n") "Base.docx"))) out)))
  (define settings (open-settings! (lambda () shell)))
  (choosing template
    (click! (find settings #:name "Template for Word files: Choose\u2026"))
    (until "the setting" (lambda () (equal? (setting-now 'notes.word-template) (path->string template)))))
  (define view (opened "Offer.md" "# Offer\n"))
  (check-equal? (document-text (exported view "Offer.docx")) "Offer\n")
  (until "the message" (lambda () (ormap (lambda (m) (regexp-match? #rx"Offer.docx. is written with the template .Office.dotx.[.]" m)) (messages))))
  (delete-file template)
  (choosing (file "None.docx")
    (run! view 'export-as-word)
    (until "to be told" (lambda () (ormap (lambda (m) (regexp-match? #rx"The template .Office.dotx. cannot be used" m)) (messages)))))
  (check-false (file-exists? (file "None.docx")))
  (reset-settings! '(notes.word-template)))
