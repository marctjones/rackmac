#lang racket/base
;; Export as Web Page (rackmac #902), as a person does it.
(require "isolated.rkt" "support.rkt" rackunit racket/file racket/string
         (only-in "../../rally/rally/draw.rkt" fill-rect! render-picture write-picture)
         "../../rackmac-kernel/main.rkt" "../files.rkt" "../window.rkt" "../workspace.rkt")
(start-shell!)
(void (open-shell!))
(define (exported view name)
  (choosing (file name)
    (run! view 'export-as-web-page)
    (until "the file" (lambda () (file-exists? (file name)))))
  (file->string (file name)))
(define (count-of rx s) (length (regexp-match* rx s)))

(test-case "the note is one page with its pictures, its chart and its diagram, and stays as it is"
  (put! "red.png" (write-picture (render-picture 20 10 (lambda (g) (fill-rect! g "#cc0000" 0 0 20 10)))))
  (define text (string-append "# Dear Ann\n\n![red](red.png) ![gone](gone.png)\n\n| m | n |\n|---|---|\n| a | 1 |\n| b | 2 |\n\n```chart\nkind: column\n```\n\n"
                              "```mermaid\nflowchart TD\n  A[Ask] --> B[Answer]\n```\n"))
  (define view (open-file! (put! "Letter.md" text)))
  (define page (exported view "Letter.html"))
  (check-true (string-contains? page "<title>Letter</title>"))
  (check-true (string-contains? page "<h1 id=\"dear-ann\">Dear Ann</h1>"))
  (check-equal? (count-of #rx"<img src=\"data:image/png;base64," page) 3)
  (check-equal? (count-of #rx"class=\"drawn\"" page) 2)
  (check-equal? (text-in view) text)
  (until "the message" (lambda () (ormap (lambda (m) (regexp-match? #rx"Letter.html. is written, without the picture .gone.png." m)) (messages)))))

(test-case "it is for notes"
  (define plain (open-file! (put! "plain.txt" "words")))
  (check-false (resolve 'command 'export-as-web-page (context-scope (make-context (current-workspace) #:view plain)))))
(close-all!)
