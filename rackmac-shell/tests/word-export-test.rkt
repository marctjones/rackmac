#lang racket/base
;; Export as Word (rackmac #613, #902), as a person does it.
(require "isolated.rkt" "support.rkt" rackunit racket/file racket/path racket/string
         (only-in "../../rally/rally/draw.rkt" fill-rect! render-picture write-picture)
         (only-in "../../rackmac-docx/main.rkt" docx-pkg document-text open-docx) (only-in "../../rackmac-docx/package.rkt" package-names package-ref)
         "../../rackmac-kernel/main.rkt" "../files.rkt" "../folders.rkt" "../window.rkt" "../workspace.rkt")
(start-shell!)
(void (open-shell!))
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
